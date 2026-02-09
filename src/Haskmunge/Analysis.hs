{-# LANGUAGE CPP #-}
module Haskmunge.Analysis
  ( extractModuleInfo
  , extractDecls
  , classifyDecl
  , declNames
  , toSourceRange
  , extractImports
  , extractExports
  , extractFreeNames
  , extractFreeRefs
  , rdrNameToQualifiedRef
  , resolveQualifiedRef
  , findLocalDeps
  , findAllDeps
  , lookupRawDecl
  , findUnusedImports
  , findAssociatedInstances
  , isOrphanInstance
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.Maybe (mapMaybe, catMaybes)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Generics (everything, mkQ)

import GHC.Hs hiding (ieNames)
import GHC.Types.SrcLoc
import GHC.Types.Name.Reader (RdrName(..), rdrNameOcc)
import GHC.Types.Name.Occurrence (occNameString)

import qualified Haskmunge.Types as HM

-- | Convert a GHC SrcSpan to our SourceRange.
toSourceRange :: SrcSpan -> Maybe HM.SourceRange
toSourceRange (RealSrcSpan rss _) = Just $ HM.SourceRange
  { HM.srStartLine = srcSpanStartLine rss
  , HM.srStartCol  = srcSpanStartCol rss
  , HM.srEndLine   = srcSpanEndLine rss
  , HM.srEndCol    = srcSpanEndCol rss
  }
toSourceRange (UnhelpfulSpan _) = Nothing

-- | Extract a human-readable name from an RdrName.
rdrNameToText :: RdrName -> Text
rdrNameToText = T.pack . occNameString . rdrNameOcc

-- | Classify a top-level declaration.
classifyDecl :: HsDecl GhcPs -> HM.DeclKind
classifyDecl (TyClD _ decl) = case decl of
  FamDecl {}    -> HM.TypeFamilyDecl
  SynDecl {}    -> HM.TypeSynDecl
  DataDecl { tcdDataDefn = defn } ->
    case dd_cons defn of
      NewTypeCon _     -> HM.NewtypeDecl
      DataTypeCons _ _ -> HM.DataDecl
  ClassDecl {}  -> HM.ClassDecl
classifyDecl (InstD _ _)      = HM.InstanceDecl
classifyDecl (ValD _ _)       = HM.FunctionDecl
classifyDecl (SigD _ _)       = HM.FunctionDecl
classifyDecl (ForD _ _)       = HM.ForeignDecl
classifyDecl (DefD _ _)       = HM.DefaultDecl
classifyDecl _                = HM.OtherDecl

-- | Extract names from a declaration.
declNames :: HsDecl GhcPs -> [Text]
declNames (TyClD _ decl) = case decl of
  FamDecl _ fd        -> [rdrNameToText (unLoc (fdLName fd))]
  SynDecl _ nm _ _ _  -> [rdrNameToText (unLoc nm)]
  DataDecl _ nm _ _ _ -> [rdrNameToText (unLoc nm)]
  ClassDecl { tcdLName = nm } -> [rdrNameToText (unLoc nm)]
declNames (ValD _ bind) = case bind of
  FunBind _ fid _ -> [rdrNameToText (unLoc fid)]
  PatBind _ pat _ -> patNames pat
  VarBind _ vid _ -> [rdrNameToText vid]
  _ -> []
declNames (SigD _ sig) = case sig of
  TypeSig _ names _ -> map (rdrNameToText . unLoc) names
  ClassOpSig _ _ names _ -> map (rdrNameToText . unLoc) names
  _ -> []
declNames (InstD _ inst) = case inst of
  ClsInstD _ ci ->
    let lsigty = cid_poly_ty ci
        sigty  = unLoc lsigty
        lbody  = sig_body sigty
        ty     = unLoc lbody
    in ["instance " <> showInstType ty]
  _ -> ["instance"]
declNames (ForD _ fd) = case fd of
  ForeignImport _ nm _ _ -> [rdrNameToText (unLoc nm)]
  ForeignExport _ nm _ _ -> [rdrNameToText (unLoc nm)]
declNames _ = []

-- | Show an instance type in a readable way.
showInstType :: HsType GhcPs -> Text
showInstType (HsForAllTy _ _ body) = showInstType (unLoc body)
showInstType (HsQualTy _ _ body) = showInstType (unLoc body)
showInstType (HsAppTy _ f a) = showInstType (unLoc f) <> " " <> showInstType (unLoc a)
showInstType (HsTyVar _ _ nm) = rdrNameToText (unLoc nm)
showInstType _ = "..."

-- | Extract pattern binding names.
patNames :: LPat GhcPs -> [Text]
patNames (L _ (VarPat _ nm)) = [rdrNameToText (unLoc nm)]
patNames (L _ (TuplePat _ pats _)) = concatMap patNames pats
patNames (L _ (ConPat _ _ details)) = case details of
  PrefixCon _ args -> concatMap patNames args
  InfixCon a b -> patNames a ++ patNames b
  RecCon _ -> []
patNames _ = []

-- | Extract declarations from a parsed module, merging type signatures with
-- their corresponding bindings.
extractDecls :: [LHsDecl GhcPs] -> [HM.DeclInfo]
extractDecls decls =
  let -- First pass: collect all type signatures and their ranges
      sigMap = Map.fromList
        [ (name, range)
        | L loc (SigD _ (TypeSig _ names _)) <- decls
        , let range = toSourceRange (locA loc)
        , name <- map (rdrNameToText . unLoc) names
        , range /= Nothing
        ]

      -- Second pass: build DeclInfos, attaching sig ranges
      mkDecl (L loc d) =
        let kind = classifyDecl d
            names = declNames d
            range = toSourceRange (locA loc)
        in case (names, range) of
          ([], _) -> []
          (_, Nothing) -> []
          (ns, Just r) ->
            [ HM.DeclInfo
              { HM.diName = n
              , HM.diKind = kind
              , HM.diRange = r
              , HM.diSigRange = Map.lookup n sigMap >>= id
              }
            | n <- ns
            , kind /= HM.FunctionDecl || not (isSigDecl d)
            ]

      isSigDecl (SigD _ _) = True
      isSigDecl _ = False

  in concatMap mkDecl decls

-- | Extract import information from a parsed module.
extractImports :: [LImportDecl GhcPs] -> [HM.ImportInfo]
extractImports = mapMaybe extractImport
  where
    extractImport (L loc imp) = do
      range <- toSourceRange (locA loc)
      let modName = T.pack . moduleNameString . unLoc . ideclName $ imp
          qual = case ideclQualified imp of
            QualifiedPre -> True
            QualifiedPost -> True
            NotQualified -> False
          alias = fmap (T.pack . moduleNameString . unLoc) (ideclAs imp)
          importList = case ideclImportList imp of
            Just (Exactly, L _ items) -> Just (concatMap ieNames items)
            _ -> Nothing
      pure HM.ImportInfo
        { HM.iiModuleName = modName
        , HM.iiQualified  = qual
        , HM.iiAlias      = alias
        , HM.iiRange      = range
        , HM.iiImportList = importList
        }

    ieNames :: LIE GhcPs -> [Text]
    ieNames (L _ ie) = case ie of
      IEVar _ nm         -> [ieName' nm]
      IEThingAbs _ nm    -> [ieName' nm]
      IEThingAll _ nm    -> [ieName' nm <> "(..)"]
      IEThingWith _ nm _ pieces -> ieName' nm : map (rdrNameToText . lieWrappedName) pieces
      _ -> []

    ieName' :: LIEWrappedName GhcPs -> Text
    ieName' = rdrNameToText . lieWrappedName

-- | Extract export information from a parsed module.
extractExports :: Maybe (LocatedL [LIE GhcPs]) -> Maybe [HM.ExportInfo]
extractExports Nothing = Nothing
extractExports (Just (L _ ies)) = Just $ catMaybes
  [ do
      range <- toSourceRange (locA loc)
      let name = case ie of
            IEVar _ nm         -> rdrNameToText (lieWrappedName nm)
            IEThingAbs _ nm    -> rdrNameToText (lieWrappedName nm)
            IEThingAll _ nm    -> rdrNameToText (lieWrappedName nm) <> "(..)"
            IEThingWith _ nm _ _ -> rdrNameToText (lieWrappedName nm)
            IEModuleContents _ m -> "module " <> T.pack (moduleNameString (unLoc m))
            _ -> "unknown"
      pure HM.ExportInfo { HM.eiName = name, HM.eiRange = range }
  | L loc ie <- ies
  ]

-- | Build a ModuleInfo from a parsed module.
extractModuleInfo :: FilePath -> Text -> HsModule GhcPs -> HM.ModuleInfo
extractModuleInfo fp src hsmod =
  let modName = case hsmodName hsmod of
        Just (L _ nm) -> T.pack (moduleNameString nm)
        Nothing       -> "Main"
      modDeclRange = case hsmodName hsmod of
        Just (L loc _) -> toSourceRange (locA loc)
        Nothing        -> Nothing
      decls = extractDecls (hsmodDecls hsmod)
      imports = extractImports (hsmodImports hsmod)
      exports = extractExports (hsmodExports hsmod)
  in HM.ModuleInfo
    { HM.miName           = modName
    , HM.miFilePath       = fp
    , HM.miSource         = src
    , HM.miDecls          = decls
    , HM.miImports        = imports
    , HM.miExports        = exports
    , HM.miRawDecls       = HM.RawDecls (hsmodDecls hsmod)
    , HM.miModuleDeclRange = modDeclRange
    }

-- | Extract all RdrNames referenced in a declaration's body.
-- Uses SYB generic traversal to find all RdrName nodes.
extractFreeNames :: LHsDecl GhcPs -> Set.Set Text
extractFreeNames decl =
  Set.fromList $ everything (++) ([] `mkQ` collectRdrName) decl
  where
    collectRdrName :: RdrName -> [Text]
    collectRdrName n = [rdrNameToText n]

-- | Convert an RdrName to a QualifiedRef preserving qualifier information.
rdrNameToQualifiedRef :: RdrName -> HM.QualifiedRef
rdrNameToQualifiedRef (Unqual occ) =
  HM.QualifiedRef Nothing (T.pack (occNameString occ))
rdrNameToQualifiedRef (Qual modName occ) =
  HM.QualifiedRef (Just (T.pack (moduleNameString modName))) (T.pack (occNameString occ))
rdrNameToQualifiedRef (Orig _ occ) =
  HM.QualifiedRef Nothing (T.pack (occNameString occ))
rdrNameToQualifiedRef (Exact name) =
  HM.QualifiedRef Nothing (T.pack (occNameString (rdrNameOcc (Exact name))))

-- | Extract all qualified references from a declaration body.
-- Same SYB traversal as extractFreeNames but collects QualifiedRef values.
extractFreeRefs :: LHsDecl GhcPs -> Set.Set HM.QualifiedRef
extractFreeRefs decl =
  Set.fromList $ everything (++) ([] `mkQ` collectRef) decl
  where
    collectRef :: RdrName -> [HM.QualifiedRef]
    collectRef n = [rdrNameToQualifiedRef n]

-- | Resolve a qualified reference to a module name using import information.
-- For qualified refs, finds the import that provides the qualifier.
-- For unqualified refs, returns Nothing (unresolvable without scope analysis).
resolveQualifiedRef :: [HM.ImportInfo] -> HM.QualifiedRef -> Maybe HM.ModuleName
resolveQualifiedRef imports (HM.QualifiedRef (Just qualifier) _) =
  case filter matchesQualifier imports of
    (imp:_) -> Just (HM.iiModuleName imp)
    []      -> Nothing
  where
    matchesQualifier imp =
      -- Check if import has an alias matching the qualifier
      HM.iiAlias imp == Just qualifier ||
      -- Or if it's a qualified import with no alias and the module name ends with qualifier
      (HM.iiQualified imp && HM.iiAlias imp == Nothing && qualifier `T.isSuffixOf` HM.iiModuleName imp)
resolveQualifiedRef _ (HM.QualifiedRef Nothing _) = Nothing

-- | Look up the raw AST node for a DeclInfo by matching source ranges.
lookupRawDecl :: HM.ModuleInfo -> HM.DeclInfo -> Maybe (LHsDecl GhcPs)
lookupRawDecl mi decl =
  let rawDecls = HM.unRawDecls (HM.miRawDecls mi)
      targetRange = HM.diRange decl
  in case filter (matchesRange targetRange) rawDecls of
       (d:_) -> Just d
       []    -> Nothing
  where
    matchesRange target (L loc _) =
      case toSourceRange (locA loc) of
        Just r  -> r == target
        Nothing -> False

-- | Look up the raw AST node for a DeclInfo's type signature.
lookupRawSigDecl :: HM.ModuleInfo -> HM.DeclInfo -> Maybe (LHsDecl GhcPs)
lookupRawSigDecl mi decl = case HM.diSigRange decl of
  Nothing -> Nothing
  Just sigRange ->
    let rawDecls = HM.unRawDecls (HM.miRawDecls mi)
    in case filter (matchesSigRange sigRange) rawDecls of
         (d:_) -> Just d
         []    -> Nothing
  where
    matchesSigRange target (L loc _) =
      case toSourceRange (locA loc) of
        Just r  -> r == target
        Nothing -> False

-- | Extract all free refs from a declaration, including its type signature.
extractAllFreeRefs :: HM.ModuleInfo -> HM.DeclInfo -> Set.Set HM.QualifiedRef
extractAllFreeRefs mi decl =
  let bodyRefs = case lookupRawDecl mi decl of
        Just rawD -> extractFreeRefs rawD
        Nothing   -> Set.empty
      sigRefs = case lookupRawSigDecl mi decl of
        Just rawS -> extractFreeRefs rawS
        Nothing   -> Set.empty
  in Set.union bodyRefs sigRefs

-- | Find declarations in the same module that a given declaration depends on.
-- Only matches unqualified references (qualified refs point to other modules).
-- Includes refs from both the body and the type signature.
findLocalDeps :: HM.ModuleInfo -> HM.DeclInfo -> [(HM.DeclInfo, LHsDecl GhcPs)]
findLocalDeps mi decl =
  let freeRefs = extractAllFreeRefs mi decl
      -- Only consider unqualified refs for local dependencies
      unqualifiedNames = Set.fromList
        [ HM.qrName r | r <- Set.toList freeRefs, HM.qrQualifier r == Nothing ]
      otherDecls = filter (\d -> HM.diName d /= HM.diName decl) (HM.miDecls mi)
  in [ (d, raw)
     | d <- otherDecls
     , HM.diName d `Set.member` unqualifiedNames
     , Just raw <- [lookupRawDecl mi d]
     ]

-- | Find all declarations across the entire project that a given declaration
-- depends on (both same-module and cross-module). Excludes the declaration itself.
-- Uses qualified refs to narrow matches: qualified refs resolve to specific modules,
-- unqualified refs match against all modules as before.
-- Includes refs from both the body and the type signature.
findAllDeps :: HM.Project -> HM.ModuleInfo -> HM.DeclInfo -> [(HM.ModuleName, HM.DeclInfo)]
findAllDeps proj srcMi decl =
  let freeRefs = extractAllFreeRefs srcMi decl
      -- Separate qualified and unqualified refs
      (qualRefs, unqualRefs) = Set.partition (\r -> HM.qrQualifier r /= Nothing) freeRefs
      -- Unqualified names (excluding the decl's own name)
      unqualNames = Set.delete (HM.diName decl)
        (Set.fromList [HM.qrName r | r <- Set.toList unqualRefs])
      -- Resolve qualified refs to (moduleName, declName) pairs
      srcImports = HM.miImports srcMi
      resolvedQuals =
        [ (resolvedMod, HM.qrName r)
        | r <- Set.toList qualRefs
        , Just resolvedMod <- [resolveQualifiedRef srcImports r]
        ]
  in -- Unqualified matches (all modules)
     [ (HM.miName mi, d)
     | (_, mi) <- Map.toList (HM.projModules proj)
     , d <- HM.miDecls mi
     , HM.diName d `Set.member` unqualNames
     , not (HM.miName mi == HM.miName srcMi && HM.diRange d == HM.diRange decl)
     ] ++
     -- Qualified matches (specific modules only)
     [ (modName, d)
     | (modName, dName) <- resolvedQuals
     , Just mi <- [Map.lookup modName (HM.projModules proj)]
     , d <- HM.miDecls mi
     , HM.diName d == dName
     ]

-- | Find imports that are no longer needed after refactoring.
-- Uses qualified refs: an import with alias "Map" is used if any
-- QualifiedRef (Just "Map") _ exists.
findUnusedImports :: HM.ModuleInfo -> [HM.ImportInfo]
findUnusedImports mi =
  let allRefs = Set.unions
        [ extractFreeRefs d | d <- HM.unRawDecls (HM.miRawDecls mi) ]
  in [ imp
     | imp <- HM.miImports mi
     , not (importUsed allRefs imp)
     ]

-- | Check if an import is used based on the set of free qualified refs in the module.
importUsed :: Set.Set HM.QualifiedRef -> HM.ImportInfo -> Bool
importUsed usedRefs imp
  -- For qualified imports (with alias), check if any ref uses that qualifier
  | HM.iiQualified imp =
      let qualifier = case HM.iiAlias imp of
            Just alias -> alias
            Nothing    -> HM.iiModuleName imp
      in any (\r -> HM.qrQualifier r == Just qualifier) (Set.toList usedRefs)
  -- For unqualified imports with explicit import lists
  | Just names <- HM.iiImportList imp =
      let unqualNames = Set.fromList
            [ HM.qrName r | r <- Set.toList usedRefs, HM.qrQualifier r == Nothing ]
      in any (\n -> n `Set.member` unqualNames || stripParens n `Set.member` unqualNames) names
  -- Open imports are always considered "used" (conservative)
  | otherwise = True
  where
    stripParens t = case T.stripSuffix "(..)" t of
      Just base -> base
      Nothing   -> t

-- | Find instance declarations in the same module that are associated with
-- a given type or class declaration. An instance is associated if its free
-- names include the type/class name.
findAssociatedInstances :: HM.ModuleInfo -> HM.DeclInfo -> [HM.DeclInfo]
findAssociatedInstances mi decl =
  case HM.diKind decl of
    HM.DataDecl    -> findInstances
    HM.NewtypeDecl -> findInstances
    HM.ClassDecl   -> findInstances
    _              -> []
  where
    declName = HM.diName decl
    findInstances =
      [ d
      | d <- HM.miDecls mi
      , HM.diKind d == HM.InstanceDecl
      , Just rawD <- [lookupRawDecl mi d]
      , let refs = extractFreeRefs rawD
            names = Set.fromList [HM.qrName r | r <- Set.toList refs]
      , declName `Set.member` names
      ]

-- | Check if placing an instance in a target module would create an orphan instance.
-- An instance is orphan if neither the class nor any type in the instance head
-- is defined in the target module.
isOrphanInstance :: HM.Project -> HM.DeclInfo -> HM.ModuleName -> Bool
isOrphanInstance proj instDecl tgtModName =
  case Map.lookup tgtModName (HM.projModules proj) of
    Nothing -> True  -- Target doesn't exist, definitely orphan
    Just tgtMod ->
      let tgtDeclNames = Set.fromList [HM.diName d | d <- HM.miDecls tgtMod]
          -- Get all free names from the instance declaration
          instNames = case lookupRawDecl tgtMod instDecl of
            Just rawD -> Set.fromList [HM.qrName r | r <- Set.toList (extractFreeRefs rawD)]
            Nothing   ->
              -- Instance might not be in target yet; try to extract from its name
              let parts = T.words (T.replace "instance " "" (HM.diName instDecl))
              in Set.fromList parts
      in Set.null (Set.intersection instNames tgtDeclNames)
