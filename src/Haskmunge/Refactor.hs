module Haskmunge.Refactor
  ( computeRefactor
  , moveDeclaration
  , moveDeclarationWithDeps
  , createModule
  , mergeModules
  , renameModule
  , splitModule
  , reorderDeclaration
  , RefactorResult(..)
  , moduleNameToPath
  , extractDeclText
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)

import Haskmunge.Types
import Haskmunge.SourceSpan
import Haskmunge.Analysis (findUnusedImports)

data RefactorResult
  = RefactorSuccess EditPlan
  | RefactorError Text
  deriving (Show, Eq)

-- | Dispatch a refactoring operation.
computeRefactor :: Project -> RefactorOp -> RefactorResult
computeRefactor proj (MoveDecl name srcMod tgtMod) =
  moveDeclaration proj name srcMod tgtMod
computeRefactor proj (CreateModule modName) =
  createModule proj modName
computeRefactor proj (MergeModules srcMod tgtMod) =
  mergeModules proj srcMod tgtMod
computeRefactor proj (RenameModule oldName newName) =
  renameModule proj oldName newName

-- | Move a declaration from one module to another.
moveDeclaration :: Project -> Text -> ModuleName -> ModuleName -> RefactorResult
moveDeclaration proj declName srcModName tgtModName =
  case (Map.lookup srcModName (projModules proj), Map.lookup tgtModName (projModules proj)) of
    (Nothing, _) -> RefactorError $ "Source module not found: " <> srcModName
    (_, Nothing) -> RefactorError $ "Target module not found: " <> tgtModName
    (Just srcMod, Just tgtMod) ->
      case findDecl declName srcMod of
        Nothing -> RefactorError $ "Declaration not found: " <> declName <> " in " <> srcModName
        Just decl ->
          let -- Extract the full declaration text (including type signature)
              declText = extractDeclText (miSource srcMod) decl
              -- Build the edit plan
              srcEdits = buildSourceEdits decl srcMod declName
              tgtEdits = buildTargetEdits tgtMod declText declName
              -- Update other modules that import the moved name from source
              otherEdits = updateImportersSelective proj srcModName tgtModName declName
              -- Compute unused import cleanup for source module
              unusedCleanup = buildUnusedImportEdits srcMod [declName]
              allEdits = Map.unionsWith (++) $
                [ Map.singleton (miFilePath srcMod) (srcEdits ++ unusedCleanup)
                , Map.singleton (miFilePath tgtMod) tgtEdits
                ] ++ otherEdits
          in RefactorSuccess $ EditPlan
              { epDescription = "Move " <> declName <> " from " <> srcModName <> " to " <> tgtModName
              , epEdits = allEdits
              , epFileRenames = Map.empty
              , epNewModules = []
              }

-- | Find a declaration by name in a module.
findDecl :: Text -> ModuleInfo -> Maybe DeclInfo
findDecl name mi = case filter (\d -> diName d == name) (miDecls mi) of
  (d:_) -> Just d
  []    -> Nothing

-- | Extract the full text of a declaration, including its type signature.
extractDeclText :: Text -> DeclInfo -> Text
extractDeclText src decl =
  let sigText = case diSigRange decl of
        Just sr -> extractText src sr <> "\n"
        Nothing -> ""
      bodyText = extractText src (diRange decl)
  in sigText <> bodyText

-- | Build edits for the source module (delete the declaration).
buildSourceEdits :: DeclInfo -> ModuleInfo -> Text -> [SourceEdit]
buildSourceEdits decl srcMod declName =
  let deleteBody = [DeleteRange (diRange decl)]
      deleteSig = case diSigRange decl of
        Just sr -> [DeleteRange sr]
        Nothing -> []
      -- Remove from export list if present
      removeExport = case miExports srcMod of
        Just exports ->
          [ DeleteRange (eiRange e)
          | e <- exports
          , eiName e == declName || eiName e == declName <> "(..)"
          ]
        Nothing -> []
  in deleteBody ++ deleteSig ++ removeExport

-- | Build edits for the target module (insert the declaration).
buildTargetEdits :: ModuleInfo -> Text -> Text -> [SourceEdit]
buildTargetEdits tgtMod declText declName =
  let srcLines = T.lines (miSource tgtMod)
      insertLine = length srcLines + 1
      insertDecl = [InsertAt insertLine ("\n" <> declText <> "\n")]
      -- Add to export list if the target has one
      addExport = case miExports tgtMod of
        Just exports | not (null exports) ->
          let lastExport = last exports
              exportLine = srEndLine (eiRange lastExport)
          in [InsertAt (exportLine + 1) ("  , " <> declName)]
        _ -> []
  in insertDecl ++ addExport

-- | Check if an import statement mentions a specific name.
importMentionsName :: Text -> ImportInfo -> Bool
importMentionsName name imp = case iiImportList imp of
  Nothing    -> True  -- open import, assume it uses everything
  Just names -> name `elem` names || any (T.isPrefixOf name) names

-- | Only update imports in modules that actually import the moved name.
updateImportersSelective :: Project -> ModuleName -> ModuleName -> Text -> [Map.Map FilePath [SourceEdit]]
updateImportersSelective proj srcModName tgtModName declName =
  [ Map.singleton (miFilePath mi) edits
  | (_, mi) <- Map.toList (projModules proj)
  , miName mi /= srcModName
  , miName mi /= tgtModName
  , let relevantImports = filter (\imp -> iiModuleName imp == srcModName) (miImports mi)
  , not (null relevantImports)
  , let usesName = any (importMentionsName declName) relevantImports
  , usesName
  , let edits = [addSpecificImport tgtModName declName mi]
  ]

-- | Create a specific import edit: import Module (name)
addSpecificImport :: ModuleName -> Text -> ModuleInfo -> SourceEdit
addSpecificImport modName declName mi =
  let importLine = case miImports mi of
        [] -> lastDeclLine mi
        imps -> maximum (map (srEndLine . iiRange) imps) + 1
  in InsertAt importLine ("import " <> modName <> " (" <> declName <> ")")

-- | Get the line after the last import or module declaration.
lastDeclLine :: ModuleInfo -> Int
lastDeclLine mi = case miDecls mi of
  [] -> 1
  ds -> minimum (map (srStartLine . diRange) ds)

-- | Create a new module.
createModule :: Project -> ModuleName -> RefactorResult
createModule proj modName =
  if Map.member modName (projModules proj)
    then RefactorError $ "Module already exists: " <> modName
    else
      let fp = moduleNameToPath (projRoot proj) modName
          content = "module " <> modName <> " where\n"
      in RefactorSuccess $ EditPlan
          { epDescription = "Create module " <> modName
          , epEdits = Map.singleton fp [InsertAt 1 content]
          , epFileRenames = Map.empty
          , epNewModules = [modName]
          }

-- | Convert a module name to a file path.
moduleNameToPath :: FilePath -> ModuleName -> FilePath
moduleNameToPath root modName =
  root ++ "/" ++ T.unpack (T.replace "." "/" modName) ++ ".hs"

-- | Merge all declarations from source module into target module.
mergeModules :: Project -> ModuleName -> ModuleName -> RefactorResult
mergeModules proj srcModName tgtModName =
  case (Map.lookup srcModName (projModules proj), Map.lookup tgtModName (projModules proj)) of
    (Nothing, _) -> RefactorError $ "Source module not found: " <> srcModName
    (_, Nothing) -> RefactorError $ "Target module not found: " <> tgtModName
    (Just srcMod, Just tgtMod) ->
      let -- Extract all declaration texts from source
          declTexts = map (extractDeclText (miSource srcMod)) (miDecls srcMod)
          allDeclText = T.intercalate "\n\n" declTexts
          -- Insert into target
          tgtLines = T.lines (miSource tgtMod)
          insertLine = length tgtLines + 1
          tgtEdits = [InsertAt insertLine ("\n" <> allDeclText <> "\n")]
          -- Update all modules that imported from source to import from target
          otherEdits = updateAllImporters proj srcModName tgtModName
          allEdits = Map.unionsWith (++) $
            Map.singleton (miFilePath tgtMod) tgtEdits : otherEdits
      in RefactorSuccess $ EditPlan
          { epDescription = "Merge " <> srcModName <> " into " <> tgtModName
          , epEdits = allEdits
          , epFileRenames = Map.empty
          , epNewModules = []
          }

-- | Rewrite all imports of srcMod to point to tgtMod.
updateAllImporters :: Project -> ModuleName -> ModuleName -> [Map.Map FilePath [SourceEdit]]
updateAllImporters proj srcModName tgtModName =
  [ Map.singleton (miFilePath mi)
    [ ReplaceRange (iiRange imp) (rebuildImport imp tgtModName)
    | imp <- miImports mi
    , iiModuleName imp == srcModName
    ]
  | (_, mi) <- Map.toList (projModules proj)
  , miName mi /= srcModName
  , miName mi /= tgtModName
  , any (\imp -> iiModuleName imp == srcModName) (miImports mi)
  ]

-- | Rebuild an import statement pointing to a new module.
rebuildImport :: ImportInfo -> ModuleName -> Text
rebuildImport imp newMod =
  "import "
  <> (if iiQualified imp then "qualified " else "")
  <> newMod
  <> fromMaybe "" (fmap (\a -> " as " <> a) (iiAlias imp))
  <> case iiImportList imp of
       Nothing -> ""
       Just items -> " (" <> T.intercalate ", " items <> ")"

-- | Move a declaration along with dependency resolutions.
-- Takes a list of (DeclInfo, DepResolution) pairs for dependencies.
moveDeclarationWithDeps :: Project -> Text -> ModuleName -> ModuleName -> [(DeclInfo, DepResolution)] -> RefactorResult
moveDeclarationWithDeps proj declName srcModName tgtModName depResolutions =
  case (Map.lookup srcModName (projModules proj), Map.lookup tgtModName (projModules proj)) of
    (Nothing, _) -> RefactorError $ "Source module not found: " <> srcModName
    (_, Nothing) -> RefactorError $ "Target module not found: " <> tgtModName
    (Just srcMod, Just tgtMod) ->
      case findDecl declName srcMod of
        Nothing -> RefactorError $ "Declaration not found: " <> declName <> " in " <> srcModName
        Just decl ->
          let -- The main declaration
              mainDeclText = extractDeclText (miSource srcMod) decl
              mainSrcEdits = buildSourceEdits decl srcMod declName

              -- Declarations to move together
              moveTogetherDecls = [ d | (d, MoveTogether) <- depResolutions ]
              moveTogetherTexts = map (extractDeclText (miSource srcMod)) moveTogetherDecls
              moveTogetherSrcEdits = concatMap (\d -> buildSourceEdits d srcMod (diName d)) moveTogetherDecls
              moveTogetherNames = map diName moveTogetherDecls

              -- Declarations that need an import in the target
              addImportDecls = [ d | (d, AddImport) <- depResolutions ]
              addImportNames = map diName addImportDecls

              -- All names being moved
              allMovedNames = declName : moveTogetherNames

              -- Combined text to insert in target
              allDeclTexts = mainDeclText : moveTogetherTexts
              combinedDeclText = T.intercalate "\n\n" allDeclTexts

              -- Target edits: insert declarations
              srcLines = T.lines (miSource tgtMod)
              insertLine = length srcLines + 1
              tgtInsertEdits = [InsertAt insertLine ("\n" <> combinedDeclText <> "\n")]

              -- Target edits: add import for "AddImport" deps from source module
              tgtImportEdits = if null addImportNames
                then []
                else [addSpecificImport srcModName (T.intercalate ", " addImportNames) tgtMod]

              -- Target edits: add exports for all moved declarations
              tgtExportEdits = concatMap (\n -> buildTargetExportEdits tgtMod n) allMovedNames

              -- Source edits: remove all moved declarations
              allSrcEdits = mainSrcEdits ++ moveTogetherSrcEdits

              -- Update other modules that import any moved name from source
              otherEdits = concatMap
                (\n -> updateImportersSelective proj srcModName tgtModName n)
                allMovedNames

              -- Unused import cleanup
              unusedCleanup = buildUnusedImportEdits srcMod allMovedNames

              allEdits = Map.unionsWith (++) $
                [ Map.singleton (miFilePath srcMod) (allSrcEdits ++ unusedCleanup)
                , Map.singleton (miFilePath tgtMod) (tgtInsertEdits ++ tgtImportEdits ++ tgtExportEdits)
                ] ++ otherEdits

              desc = "Move " <> declName
                  <> (if null moveTogetherDecls then "" else " (+" <> T.pack (show (length moveTogetherDecls)) <> " deps)")
                  <> " from " <> srcModName <> " to " <> tgtModName

          in RefactorSuccess $ EditPlan
              { epDescription = desc
              , epEdits = allEdits
              , epFileRenames = Map.empty
              , epNewModules = []
              }

-- | Build just the export edits for a target module (without insertion).
buildTargetExportEdits :: ModuleInfo -> Text -> [SourceEdit]
buildTargetExportEdits tgtMod dName =
  case miExports tgtMod of
    Just exports | not (null exports) ->
      let lastExport = last exports
          exportLine = srEndLine (eiRange lastExport)
      in [InsertAt (exportLine + 1) ("  , " <> dName)]
    _ -> []

-- | Build edits to remove unused imports from a module after removing declarations.
buildUnusedImportEdits :: ModuleInfo -> [Text] -> [SourceEdit]
buildUnusedImportEdits mi removedNames =
  let unused = findUnusedImports mi
      -- Only clean up imports that are unused AND are related to removed names
      -- (to be conservative and not remove unrelated imports)
      relevantUnused = filter (isRelatedToRemoved removedNames) unused
  in map (\imp -> DeleteRange (iiRange imp)) relevantUnused

-- | Check if an import might be related to removed declarations.
isRelatedToRemoved :: [Text] -> ImportInfo -> Bool
isRelatedToRemoved removedNames imp = case iiImportList imp of
  Nothing -> False  -- never auto-remove open imports
  Just names -> all (\n -> any (`T.isPrefixOf` n) removedNames || any (n `T.isPrefixOf`) removedNames) names

-- | Rename a module: update module declaration, file path, and all imports across the project.
renameModule :: Project -> ModuleName -> ModuleName -> RefactorResult
renameModule proj oldName newName
  | not (Map.member oldName (projModules proj)) =
      RefactorError $ "Module not found: " <> oldName
  | Map.member newName (projModules proj) =
      RefactorError $ "Module already exists: " <> newName
  | otherwise =
      case Map.lookup oldName (projModules proj) of
        Nothing -> RefactorError $ "Module not found: " <> oldName
        Just oldMod ->
          let -- For module declaration, we need to replace the whole line
              -- because ReplaceRange deletes then inserts a new line.
              -- Find the module declaration line and do a text replacement.
              modDeclEdits = case miModuleDeclRange oldMod of
                Just range ->
                  let srcLines = T.lines (miSource oldMod)
                      lineIdx = srStartLine range - 1
                      origLine = if lineIdx < length srcLines then srcLines !! lineIdx else ""
                      newLine = T.replace oldName newName origLine
                      lineRange = SourceRange (srStartLine range) 1 (srStartLine range) (T.length origLine)
                  in [ReplaceRange lineRange newLine]
                Nothing    -> []
              reExportEdits = case miExports oldMod of
                Just exports ->
                  [ ReplaceRange (eiRange e) ("module " <> newName)
                  | e <- exports
                  , eiName e == "module " <> oldName
                  ]
                Nothing -> []
              srcEdits = Map.singleton (miFilePath oldMod) (modDeclEdits ++ reExportEdits)
              importEdits = Map.fromListWith (++)
                [ (miFilePath mi, [ReplaceRange (iiRange imp) (rebuildImport imp newName)])
                | (_, mi) <- Map.toList (projModules proj)
                , miName mi /= oldName
                , imp <- miImports mi
                , iiModuleName imp == oldName
                ]
              newPath = moduleNameToPath (projRoot proj) newName
              fileRenames = Map.singleton (miFilePath oldMod) newPath
              allEdits = Map.unionWith (++) srcEdits importEdits
          in RefactorSuccess $ EditPlan
              { epDescription = "Rename " <> oldName <> " to " <> newName
              , epEdits = allEdits
              , epFileRenames = fileRenames
              , epNewModules = []
              }

-- | Split selected declarations from a module into a new module.
splitModule :: Project -> ModuleName -> ModuleName -> [Text] -> RefactorResult
splitModule proj srcModName newModName declNames
  | not (Map.member srcModName (projModules proj)) =
      RefactorError $ "Source module not found: " <> srcModName
  | Map.member newModName (projModules proj) =
      RefactorError $ "Module already exists: " <> newModName
  | null declNames =
      RefactorError "No declarations selected for split"
  | otherwise =
      case Map.lookup srcModName (projModules proj) of
        Nothing -> RefactorError $ "Source module not found: " <> srcModName
        Just srcMod ->
          let declsToMove = filter (\d -> diName d `elem` declNames) (miDecls srcMod)
              remainingDecls = filter (\d -> diName d `notElem` declNames) (miDecls srcMod)
              movedTexts = map (extractDeclText (miSource srcMod)) declsToMove
              combinedText = T.intercalate "\n\n" movedTexts
              newModHeader = "module " <> newModName <> " where\n"
              srcImportTexts = [ extractImportText (miSource srcMod) imp
                               | imp <- miImports srcMod ]
              importBlock = if null srcImportTexts then ""
                            else "\n" <> T.unlines srcImportTexts
              newModContent = newModHeader <> importBlock <> "\n" <> combinedText <> "\n"
              newModPath = moduleNameToPath (projRoot proj) newModName
              newModEdits = Map.singleton newModPath [InsertAt 1 newModContent]
              srcDeleteEdits = concatMap (\d -> buildSourceEdits d srcMod (diName d)) declsToMove
              movedNames = map diName declsToMove
              remainingNames = map diName remainingDecls
              needsImport = any (\rn -> any (\mn -> mn `elem` extractDeclRefNames srcMod rn) movedNames) remainingNames
              srcImportOfNew = if needsImport
                then [addSpecificImport newModName (T.intercalate ", " movedNames) srcMod]
                else []
              srcEdits = Map.singleton (miFilePath srcMod) (srcDeleteEdits ++ srcImportOfNew)
              otherEdits = concatMap
                (\n -> updateImportersSelective proj srcModName newModName n)
                movedNames
              allEdits = Map.unionsWith (++) (newModEdits : srcEdits : otherEdits)
          in RefactorSuccess $ EditPlan
              { epDescription = "Split " <> T.pack (show (length declNames)) <> " declarations from " <> srcModName <> " into " <> newModName
              , epEdits = allEdits
              , epFileRenames = Map.empty
              , epNewModules = [newModName]
              }

-- | Extract the raw text of an import statement.
extractImportText :: Text -> ImportInfo -> Text
extractImportText src imp =
  let range = iiRange imp
      allLines = T.lines src
      selected = take (srEndLine range - srStartLine range + 1) (drop (srStartLine range - 1) allLines)
  in T.unlines selected

-- | Get names referenced by a declaration (simplified: just check if the name appears in the decl text).
extractDeclRefNames :: ModuleInfo -> Text -> [Text]
extractDeclRefNames mi dName =
  case findDecl dName mi of
    Just d ->
      let declText = extractDeclText (miSource mi) d
      in T.words declText  -- simplified: all words in the declaration
    Nothing -> []

-- | Reorder a declaration by swapping it with its neighbor.
reorderDeclaration :: ModuleInfo -> Int -> Direction -> RefactorResult
reorderDeclaration mi idx dir =
  let decls = miDecls mi
      n = length decls
      otherIdx = case dir of
        MoveUp   -> idx - 1
        MoveDown -> idx + 1
  in if idx < 0 || idx >= n
       then RefactorError "Declaration index out of range"
     else if otherIdx < 0 || otherIdx >= n
       then RefactorError "Cannot move further in that direction"
     else
       let declA = decls !! idx       -- the one being moved
           declB = decls !! otherIdx  -- the neighbor
           -- Extract full texts (sig + body) of both
           textA = extractDeclText (miSource mi) declA
           textB = extractDeclText (miSource mi) declB
           -- Determine which has the later range (must edit bottom-to-top)
           (laterDecl, laterText, earlierDecl, earlierText) =
             if srStartLine (diRange declA) > srStartLine (diRange declB)
             then (declA, textB, declB, textA)  -- A is later, replace A with B's text and B with A's
             else (declB, textA, declA, textB)   -- B is later, replace B with A's text and A with B's
           -- Build the ranges to replace (including sig if present)
           fullRange d = case diSigRange d of
             Just sr -> SourceRange (srStartLine sr) (srStartCol sr) (srEndLine (diRange d)) (srEndCol (diRange d))
             Nothing -> diRange d
           edits = [ ReplaceRange (fullRange laterDecl) laterText
                   , ReplaceRange (fullRange earlierDecl) earlierText
                   ]
       in RefactorSuccess $ EditPlan
           { epDescription = "Reorder declaration: " <> diName declA
           , epEdits = Map.singleton (miFilePath mi) edits
           , epFileRenames = Map.empty
           , epNewModules = []
           }
