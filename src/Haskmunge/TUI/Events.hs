module Haskmunge.TUI.Events
  ( handleEvent
  ) where

import Brick
import Brick.Widgets.List
import qualified Graphics.Vty as Vty
import Lens.Micro ((^.), (.~), (%~), (&))
import qualified Data.Map.Strict as Map
import qualified Data.Vector as Vec
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (takeDirectory)

import Haskmunge.Types
import Haskmunge.TUI.State
import Haskmunge.Refactor
import Haskmunge.SourceSpan (applyEdits, computeDiff, trimDiff)
import Haskmunge.Parser (parseProject)
import Haskmunge.Analysis (findAllDeps, findAssociatedInstances, isOrphanInstance)
import Haskmunge.Compile (checkCompilation, CompileResult(..), addModuleToCabal)
import Haskmunge.DepGraph (checkMoveForCycles, CycleCheckResult(..))
import Haskmunge.Formatter (runFormatter, FormatterConfig(..), Formatter(..))

-- | Main event handler.
handleEvent :: BrickEvent ResourceName e -> EventM ResourceName AppState ()
handleEvent (VtyEvent (Vty.EvKey key mods)) =
  handleKey key mods
handleEvent _ = pure ()

-- | Dispatch key events based on the current dialog state.
handleKey :: Vty.Key -> [Vty.Modifier] -> EventM ResourceName AppState ()
handleKey key mods = do
  st <- get
  case st ^. appModalDialog of
    NoDialog              -> handleMainKey key mods
    MoveTargetDialog      -> handleTargetKey MoveTargetDialog key
    CreateModuleDialog    -> handleCreateKey key
    MergeTargetDialog     -> handleTargetKey MergeTargetDialog key
    PreviewDialog         -> handlePreviewKey key
    ErrorDialog _         -> handleErrorKey key
    HelpDialog            -> handleHelpKey key
    DepResolutionDialog   -> handleDepResolutionKey key
    CompileResultDialog _ -> handleCompileResultKey key
    CycleWarningDialog _  -> handleCycleWarningKey key
    RenameModuleDialog    -> handleRenameKey key
    SplitModuleDialog     -> handleSplitKey key

-- | Handle keys in the main (no dialog) view.
handleMainKey :: Vty.Key -> [Vty.Modifier] -> EventM ResourceName AppState ()
handleMainKey key mods = case key of
  Vty.KEsc -> halt
  Vty.KChar 'q' -> halt
  Vty.KChar '\t' -> modify (appActivePane %~ togglePane)
  Vty.KChar 'j' -> navigateDown
  Vty.KDown -> navigateDown
  Vty.KChar 'k' -> navigateUp
  Vty.KUp -> navigateUp
  Vty.KEnter -> selectCurrent
  Vty.KChar 'm' | notElem Vty.MShift mods -> startMove
  Vty.KChar 'M' -> startMerge
  Vty.KChar 'n' -> modify (appModalDialog .~ CreateModuleDialog)
  Vty.KChar 'c' -> startCompileCheck
  Vty.KChar '?' -> modify (appModalDialog .~ HelpDialog)
  -- Module rename (r in module pane)
  Vty.KChar 'r' -> startRename
  -- Multi-select for split (Space in decl pane)
  Vty.KChar ' ' -> toggleMultiSelect
  -- Split module (s in decl pane)
  Vty.KChar 's' -> startSplit
  -- Declaration reordering (J/K in decl pane)
  Vty.KChar 'J' -> reorderDown
  Vty.KChar 'K' -> reorderUp
  -- Formatter
  Vty.KChar 'f' | notElem Vty.MShift mods -> formatCurrentModule
  Vty.KChar 'F' -> toggleFormatter
  _ -> pure ()

-- | Toggle between module and declaration panes.
togglePane :: ActivePane -> ActivePane
togglePane ModulePane = DeclPane
togglePane DeclPane   = ModulePane

-- | Navigate down in the active list.
navigateDown :: EventM ResourceName AppState ()
navigateDown = do
  st <- get
  case st ^. appActivePane of
    ModulePane -> do
      zoom appModuleList $ modify (listMoveDown)
      syncDeclList
    DeclPane ->
      zoom appDeclList $ modify (listMoveDown)

-- | Navigate up in the active list.
navigateUp :: EventM ResourceName AppState ()
navigateUp = do
  st <- get
  case st ^. appActivePane of
    ModulePane -> do
      zoom appModuleList $ modify (listMoveUp)
      syncDeclList
    DeclPane ->
      zoom appDeclList $ modify (listMoveUp)

-- | When a module is selected, update the declaration list.
selectCurrent :: EventM ResourceName AppState ()
selectCurrent = do
  st <- get
  case st ^. appActivePane of
    ModulePane -> do
      syncDeclList
      modify (appActivePane .~ DeclPane)
    DeclPane -> pure ()

-- | Sync the declaration list to match the selected module.
syncDeclList :: EventM ResourceName AppState ()
syncDeclList = do
  st <- get
  let sel = listSelectedElement (st ^. appModuleList)
  case sel of
    Just (_, modName) -> do
      let proj = st ^. appProject
      case Map.lookup modName (projModules proj) of
        Just mi -> do
          let decls = miDecls mi
              declVec = Vec.fromList decls
          modify $ (appDeclList .~ list DeclListWidget declVec 1)
                 . (appSelectedModule .~ Just modName)
                 . (appStatusMessage .~ modName <> " (" <> T.pack (show (length decls)) <> " declarations)")
        Nothing -> pure ()
    Nothing -> pure ()

-- | Start a move operation.
startMove :: EventM ResourceName AppState ()
startMove = do
  st <- get
  case st ^. appActivePane of
    DeclPane ->
      case listSelectedElement (st ^. appDeclList) of
        Just (_, decl) -> do
          let currentMod = st ^. appSelectedModule
              allMods = Map.keys (projModules (st ^. appProject))
              filtered = filter (\m -> Just m /= currentMod) allMods
              targetList = list TargetModuleListWidget (Vec.fromList filtered) 1
          modify $ (appSelectedDecl .~ Just decl)
                 . (appTargetModuleIdx .~ targetList)
                 . (appModalDialog .~ MoveTargetDialog)
                 . (appStatusMessage .~ "Select target module for " <> diName decl)
        Nothing ->
          modify (appStatusMessage .~ "No declaration selected")
    ModulePane ->
      modify (appStatusMessage .~ "Switch to declaration pane first (Tab)")

-- | Start a merge operation.
startMerge :: EventM ResourceName AppState ()
startMerge = do
  st <- get
  case listSelectedElement (st ^. appModuleList) of
    Just (_, modName) -> do
      let allMods = Map.keys (projModules (st ^. appProject))
          filtered = filter (/= modName) allMods
          targetList = list TargetModuleListWidget (Vec.fromList filtered) 1
      modify $ (appSelectedModule .~ Just modName)
             . (appTargetModuleIdx .~ targetList)
             . (appModalDialog .~ MergeTargetDialog)
             . (appStatusMessage .~ "Select target module to merge " <> modName <> " into")
    Nothing ->
      modify (appStatusMessage .~ "No module selected")

-- | Handle keys in target-selection modal (move or merge).
handleTargetKey :: ModalDialog -> Vty.Key -> EventM ResourceName AppState ()
handleTargetKey dialog key = case key of
  Vty.KEsc -> modify (appModalDialog .~ NoDialog)
  Vty.KChar 'j' -> zoom appTargetModuleIdx $ modify listMoveDown
  Vty.KDown -> zoom appTargetModuleIdx $ modify listMoveDown
  Vty.KChar 'k' -> zoom appTargetModuleIdx $ modify listMoveUp
  Vty.KUp -> zoom appTargetModuleIdx $ modify listMoveUp
  Vty.KEnter -> confirmTarget dialog
  _ -> pure ()

-- | Confirm target selection and compute refactor preview.
confirmTarget :: ModalDialog -> EventM ResourceName AppState ()
confirmTarget dialog = do
  st <- get
  case listSelectedElement (st ^. appTargetModuleIdx) of
    Just (_, tgtMod) -> do
      let proj = st ^. appProject
      case dialog of
        MoveTargetDialog ->
          case (st ^. appSelectedDecl, st ^. appSelectedModule) of
            (Just decl, Just srcMod) -> do
              -- Check for dependencies across the whole project before proceeding
              case Map.lookup srcMod (projModules proj) of
                Just srcModInfo ->
                  let allDeps = findAllDeps proj srcModInfo decl
                      -- Filter out deps that are already in the target module
                      relevantDeps = filter (\(modName, _) -> modName /= tgtMod) allDeps
                      -- Find associated instances for the moved declaration
                      assocInstances = findAssociatedInstances srcModInfo decl
                      -- Filter out instances already in relevantDeps
                      existingNames = map (diName . snd) relevantDeps
                      newInstances = filter (\d -> diName d `notElem` existingNames) assocInstances
                      -- Build dep entries for regular deps
                      regDepEntries = [ DepEntry (diName d) (diKind d)
                                          (if modName == srcMod then MoveTogether else AddImport)
                                          Nothing
                                      | (modName, d) <- relevantDeps ]
                      -- Build dep entries for associated instances (default MoveTogether)
                      instDepEntries = [ DepEntry (diName d) InstanceDecl MoveTogether Nothing
                                       | d <- newInstances ]
                      depEntries = regDepEntries ++ instDepEntries
                  in if null depEntries
                    then do
                      -- No dependencies (or all already in target), proceed directly
                      showMovePreview proj (diName decl) srcMod tgtMod []
                    else do
                      -- Has dependencies, open resolution dialog
                      let pending = PendingMove (diName decl) srcMod tgtMod
                      modify $ (appDepEntries .~ depEntries)
                             . (appDepEntryIdx .~ 0)
                             . (appPendingMove .~ Just pending)
                             . (appModalDialog .~ DepResolutionDialog)
                             . (appStatusMessage .~ "Resolve dependencies for " <> diName decl)
                Nothing ->
                  modify (appModalDialog .~ ErrorDialog ("Module not found: " <> srcMod))
            _ ->
              modify (appModalDialog .~ ErrorDialog "No declaration or module selected")

        MergeTargetDialog ->
          case st ^. appSelectedModule of
            Just srcMod ->
              case computeRefactor proj (MergeModules srcMod tgtMod) of
                RefactorSuccess plan -> do
                  let diffs = buildPreviewDiff proj plan
                  modify $ (appDiffLines .~ diffs)
                         . (appDiffEditPlan .~ Just plan)
                         . (appModalDialog .~ PreviewDialog)
                         . (appStatusMessage .~ epDescription plan)
                RefactorError err ->
                  modify (appModalDialog .~ ErrorDialog err)
            Nothing ->
              modify (appModalDialog .~ ErrorDialog "No module selected")
        _ ->
          modify (appModalDialog .~ ErrorDialog "Invalid refactor operation")
    Nothing -> pure ()

-- | Show the move preview with resolved dependencies.
-- Checks for circular dependencies before proceeding.
showMovePreview :: Project -> T.Text -> ModuleName -> ModuleName -> [(DeclInfo, DepResolution)] -> EventM ResourceName AppState ()
showMovePreview proj declName srcMod tgtMod depResolutions =
  let -- Check for cycles first
      depResForCycle = [ (diName d, r) | (d, r) <- depResolutions ]
      cycleCheck = checkMoveForCycles proj srcMod tgtMod depResForCycle
  in case cycleCheck of
    CycleFound cyclePath -> do
      -- Store pending move for resuming after user confirms
      let pending = PendingMove declName srcMod tgtMod
      modify $ (appPendingMove .~ Just pending)
             . (appModalDialog .~ CycleWarningDialog cyclePath)
             . (appStatusMessage .~ "Circular dependency warning")
    NoCycle ->
      doMovePreview proj declName srcMod tgtMod depResolutions

-- | Actually perform the move preview (after cycle check passes or user confirms).
doMovePreview :: Project -> T.Text -> ModuleName -> ModuleName -> [(DeclInfo, DepResolution)] -> EventM ResourceName AppState ()
doMovePreview proj declName srcMod tgtMod depResolutions =
  case moveDeclarationWithDeps proj declName srcMod tgtMod depResolutions of
    RefactorSuccess plan -> do
      let diffs = buildPreviewDiff proj plan
      modify $ (appDiffLines .~ diffs)
             . (appDiffEditPlan .~ Just plan)
             . (appModalDialog .~ PreviewDialog)
             . (appStatusMessage .~ epDescription plan)
             . (appPendingMove .~ Nothing)
             . (appDepEntries .~ [])
    RefactorError err ->
      modify $ (appModalDialog .~ ErrorDialog err)
             . (appPendingMove .~ Nothing)
             . (appDepEntries .~ [])

-- | Build a combined diff preview from an edit plan.
-- Shows only changed lines with 3 lines of context, separated by file headers.
buildPreviewDiff :: Project -> EditPlan -> [DiffLine]
buildPreviewDiff proj plan =
  concatMap fileDiff (Map.toList (epEdits plan))
  where
    fileDiff (fp, edits) =
      let original = case findModuleByPath proj fp of
            Just mi -> miSource mi
            Nothing -> ""
          modified = applyEdits original edits
          diff = computeDiff original modified
          trimmed = trimDiff 3 diff
      in if null trimmed
           then []
           else [DiffFileHeader (T.pack fp)] ++ trimmed ++ [DiffSeparator]

    findModuleByPath p fp =
      let mods = Map.elems (projModules p)
      in case filter (\mi -> miFilePath mi == fp) mods of
           (m:_) -> Just m
           []    -> Nothing

-- | Handle keys in the create-module dialog.
handleCreateKey :: Vty.Key -> EventM ResourceName AppState ()
handleCreateKey key = case key of
  Vty.KEsc -> modify $ (appModalDialog .~ NoDialog) . (appModuleInput .~ "")
  Vty.KEnter -> do
    st <- get
    let modName = st ^. appModuleInput
    if T.null modName
      then modify (appStatusMessage .~ "Module name cannot be empty")
      else do
        let proj = st ^. appProject
        case computeRefactor proj (CreateModule modName) of
          RefactorSuccess plan -> do
            let diffs = [DiffAdded $ "module " <> modName <> " where"]
            modify $ (appDiffLines .~ diffs)
                   . (appDiffEditPlan .~ Just plan)
                   . (appModalDialog .~ PreviewDialog)
                   . (appModuleInput .~ "")
          RefactorError err ->
            modify $ (appModalDialog .~ ErrorDialog err) . (appModuleInput .~ "")
  Vty.KBS -> modify (appModuleInput %~ (\t -> if T.null t then t else T.init t))
  Vty.KChar c -> modify (appModuleInput %~ (`T.snoc` c))
  _ -> pure ()

-- | Handle keys in the preview dialog.
handlePreviewKey :: Vty.Key -> EventM ResourceName AppState ()
handlePreviewKey key = case key of
  Vty.KEsc -> modify $ (appModalDialog .~ NoDialog)
                      . (appDiffLines .~ [])
                      . (appDiffEditPlan .~ Nothing)
  Vty.KEnter -> applyEditPlan
  Vty.KChar 'j' -> scrollPreview 1
  Vty.KDown     -> scrollPreview 1
  Vty.KChar 'k' -> scrollPreview (-1)
  Vty.KUp       -> scrollPreview (-1)
  _ -> pure ()

-- | Scroll the preview viewport by the given number of lines.
scrollPreview :: Int -> EventM ResourceName AppState ()
scrollPreview n = do
  let vp = viewportScroll PreviewViewport
  vScrollBy vp n

-- | Apply the current edit plan to disk and reparse.
applyEditPlan :: EventM ResourceName AppState ()
applyEditPlan = do
  st <- get
  case st ^. appDiffEditPlan of
    Nothing -> modify (appStatusMessage .~ "No changes to apply")
    Just plan -> do
      let proj = st ^. appProject
          fmtCfg = st ^. appFormatterConfig
          selectedMod = st ^. appSelectedModule
      -- Apply edits to each file
      suspendAndResume $ do
        mapM_ (applyFileEdits proj) (Map.toList (epEdits plan))
        -- Process file renames
        mapM_ (\(oldPath, newPath) -> do
          createDirectoryIfMissing True (takeDirectory newPath)
          renameFile oldPath newPath
          ) (Map.toList (epFileRenames plan))
        -- Add new modules to the cabal file
        mapM_ (addModuleToCabal (projRoot proj)) (epNewModules plan)
        -- Auto-format modified files if formatter is enabled
        when' (fcFormatter fmtCfg /= NoFormatter) $
          mapM_ (\fp -> do
            let actualPath = maybe fp id (Map.lookup fp (epFileRenames plan))
            _ <- runFormatter fmtCfg actualPath
            pure ()
          ) (Map.keys (epEdits plan))
        -- Reparse the project
        newProj <- parseProject (projRoot proj)
        let newSt = initialState newProj
            newModNames = Map.keys (projModules newProj)
            -- Preserve module selection: find index of previously selected module
            (modIdx, selMod, declList) = case selectedMod of
              Just m | m `elem` newModNames ->
                let idx = length (takeWhile (/= m) newModNames)
                    dl = case Map.lookup m (projModules newProj) of
                           Just mi -> list DeclListWidget (Vec.fromList (miDecls mi)) 1
                           Nothing -> newSt ^. appDeclList
                in (idx, Just m, dl)
              _ -> (0, newSt ^. appSelectedModule, newSt ^. appDeclList)
        pure $ newSt & appStatusMessage .~ "Applied: " <> epDescription plan
                     & appFormatterConfig .~ fmtCfg
                     & appSelectedModule .~ selMod
                     & appModuleList %~ listMoveTo modIdx
                     & appDeclList .~ declList
                     & appActivePane .~ ModulePane

-- | Apply edits to a single file.
applyFileEdits :: Project -> (FilePath, [SourceEdit]) -> IO ()
applyFileEdits proj (fp, edits) = do
  let original = case findModuleByPath proj fp of
        Just mi -> miSource mi
        Nothing -> ""
  let modified = applyEdits original edits
  createDirectoryIfMissing True (takeDirectory fp)
  TIO.writeFile fp modified
  where
    findModuleByPath p path =
      let mods = Map.elems (projModules p)
      in case filter (\mi -> miFilePath mi == path) mods of
           (m:_) -> Just m
           []    -> Nothing

-- | Handle keys in error dialog.
handleErrorKey :: Vty.Key -> EventM ResourceName AppState ()
handleErrorKey Vty.KEsc = modify (appModalDialog .~ NoDialog)
handleErrorKey _ = pure ()

-- | Handle keys in help dialog.
handleHelpKey :: Vty.Key -> EventM ResourceName AppState ()
handleHelpKey Vty.KEsc = modify (appModalDialog .~ NoDialog)
handleHelpKey _ = pure ()

-- | Handle keys in the dependency resolution dialog.
handleDepResolutionKey :: Vty.Key -> EventM ResourceName AppState ()
handleDepResolutionKey key = case key of
  Vty.KEsc -> do
    modify $ (appModalDialog .~ NoDialog)
           . (appDepEntries .~ [])
           . (appDepEntryIdx .~ 0)
           . (appPendingMove .~ Nothing)
  Vty.KChar 'j' -> moveDepIdx 1
  Vty.KDown     -> moveDepIdx 1
  Vty.KChar 'k' -> moveDepIdx (-1)
  Vty.KUp       -> moveDepIdx (-1)
  Vty.KChar ' ' -> cycleDepChoice
  Vty.KChar 's' -> cycleDepChoice  -- alternative key
  Vty.KEnter    -> confirmDepResolution
  _ -> pure ()

-- | Move the selected dependency index.
moveDepIdx :: Int -> EventM ResourceName AppState ()
moveDepIdx delta = do
  st <- get
  let entries = st ^. appDepEntries
      idx = st ^. appDepEntryIdx
      newIdx = max 0 (min (length entries - 1) (idx + delta))
  modify (appDepEntryIdx .~ newIdx)

-- | Cycle the resolution choice for the selected dependency.
-- For instance declarations, warn about orphan instances when not moving together.
cycleDepChoice :: EventM ResourceName AppState ()
cycleDepChoice = do
  st <- get
  let entries = st ^. appDepEntries
      idx = st ^. appDepEntryIdx
  when (idx < length entries) $ do
    let entry = entries !! idx
        newChoice = case deChoice entry of
          MoveTogether -> AddImport
          AddImport    -> SkipDep
          SkipDep      -> MoveTogether
        -- Check for orphan instance warning
        proj = st ^. appProject
        warning = case (deKind entry, newChoice) of
          (InstanceDecl, SkipDep) ->
            case st ^. appPendingMove of
              Just pm ->
                case findDeclInProject (deName entry) (pmSrcModule pm) proj of
                  Just d | isOrphanInstance proj d (pmTgtModule pm) ->
                    Just "Would create orphan instance"
                  _ -> Nothing
              Nothing -> Nothing
          (InstanceDecl, AddImport) ->
            case st ^. appPendingMove of
              Just pm ->
                case findDeclInProject (deName entry) (pmSrcModule pm) proj of
                  Just d | isOrphanInstance proj d (pmTgtModule pm) ->
                    Just "Would create orphan instance"
                  _ -> Nothing
              Nothing -> Nothing
          _ -> Nothing
        newEntry = entry { deChoice = newChoice, deWarning = warning }
        newEntries = take idx entries ++ [newEntry] ++ drop (idx + 1) entries
    modify (appDepEntries .~ newEntries)

-- | Confirm dependency resolution and proceed with move.
confirmDepResolution :: EventM ResourceName AppState ()
confirmDepResolution = do
  st <- get
  case st ^. appPendingMove of
    Nothing -> modify (appModalDialog .~ ErrorDialog "No pending move")
    Just pm -> do
      let proj = st ^. appProject
          entries = st ^. appDepEntries
          srcModName = pmSrcModule pm
          -- Find the actual DeclInfo for each dep entry, searching all modules
          resolutions =
            [ (d, deChoice e)
            | e <- entries
            , Just d <- [findDeclInProject (deName e) srcModName proj]
            ]
      showMovePreview proj (pmDeclName pm) srcModName (pmTgtModule pm) resolutions

-- | Find a declaration by name, preferring the source module but searching all modules.
findDeclInProject :: T.Text -> ModuleName -> Project -> Maybe DeclInfo
findDeclInProject name srcModName proj =
  -- First check source module
  case Map.lookup srcModName (projModules proj) >>= findDeclByName name of
    Just d  -> Just d
    Nothing ->
      -- Search all other modules
      let allDecls = [ d
                     | (_, mi) <- Map.toList (projModules proj)
                     , d <- miDecls mi
                     , diName d == name
                     ]
      in case allDecls of
           (d:_) -> Just d
           []    -> Nothing

-- | Find a declaration by name in a module.
findDeclByName :: T.Text -> ModuleInfo -> Maybe DeclInfo
findDeclByName name mi = case filter (\d -> diName d == name) (miDecls mi) of
  (d:_) -> Just d
  []    -> Nothing

-- | When: a Control.Monad import isn't worth it
when :: Bool -> EventM ResourceName AppState () -> EventM ResourceName AppState ()
when True  action = action
when False _      = pure ()

-- | IO version of when
when' :: Bool -> IO () -> IO ()
when' True  action = action
when' False _      = pure ()

-- | Start a compile check.
startCompileCheck :: EventM ResourceName AppState ()
startCompileCheck = do
  st <- get
  let root = projRoot (st ^. appProject)
  modify (appStatusMessage .~ "Compiling...")
  suspendAndResume $ do
    result <- checkCompilation root
    let msg = case result of
          CompileSuccess   -> "Compilation successful!"
          CompileFailure e -> "Compilation failed:\n" <> e
        statusMsg = case result of
          CompileSuccess   -> "Build OK"
          CompileFailure _ -> "Build FAILED"
    pure $ st & appModalDialog .~ CompileResultDialog msg
              & appStatusMessage .~ statusMsg

-- | Handle keys in the compile result dialog.
handleCompileResultKey :: Vty.Key -> EventM ResourceName AppState ()
handleCompileResultKey Vty.KEsc = modify (appModalDialog .~ NoDialog)
handleCompileResultKey (Vty.KChar 'j') = scrollPreview 1
handleCompileResultKey Vty.KDown       = scrollPreview 1
handleCompileResultKey (Vty.KChar 'k') = scrollPreview (-1)
handleCompileResultKey Vty.KUp         = scrollPreview (-1)
handleCompileResultKey _ = pure ()

-- | Handle keys in the cycle warning dialog.
-- Enter: proceed anyway, Esc: cancel.
handleCycleWarningKey :: Vty.Key -> EventM ResourceName AppState ()
handleCycleWarningKey Vty.KEnter = do
  st <- get
  case st ^. appPendingMove of
    Just pm -> do
      let proj = st ^. appProject
          entries = st ^. appDepEntries
          srcModName = pmSrcModule pm
          resolutions =
            [ (d, deChoice e)
            | e <- entries
            , Just d <- [findDeclInProject (deName e) srcModName proj]
            ]
      doMovePreview proj (pmDeclName pm) srcModName (pmTgtModule pm) resolutions
    Nothing ->
      modify $ (appModalDialog .~ NoDialog)
             . (appStatusMessage .~ "No pending move")
handleCycleWarningKey Vty.KEsc =
  modify $ (appModalDialog .~ NoDialog)
         . (appPendingMove .~ Nothing)
         . (appDepEntries .~ [])
         . (appStatusMessage .~ "Move cancelled")
handleCycleWarningKey _ = pure ()

-- | Start a module rename operation.
startRename :: EventM ResourceName AppState ()
startRename = do
  st <- get
  case st ^. appActivePane of
    ModulePane ->
      case listSelectedElement (st ^. appModuleList) of
        Just (_, modName) ->
          modify $ (appRenameInput .~ modName)
                 . (appSelectedModule .~ Just modName)
                 . (appModalDialog .~ RenameModuleDialog)
                 . (appStatusMessage .~ "Rename module: " <> modName)
        Nothing ->
          modify (appStatusMessage .~ "No module selected")
    DeclPane ->
      modify (appStatusMessage .~ "Switch to module pane first (Tab)")

-- | Handle keys in the rename module dialog.
handleRenameKey :: Vty.Key -> EventM ResourceName AppState ()
handleRenameKey key = case key of
  Vty.KEsc -> modify $ (appModalDialog .~ NoDialog) . (appRenameInput .~ "")
  Vty.KEnter -> do
    st <- get
    let newName = st ^. appRenameInput
    if T.null newName
      then modify (appStatusMessage .~ "Module name cannot be empty")
      else case st ^. appSelectedModule of
        Just oldName -> do
          let proj = st ^. appProject
          case computeRefactor proj (RenameModule oldName newName) of
            RefactorSuccess plan -> do
              let diffs = buildPreviewDiff proj plan
              modify $ (appDiffLines .~ diffs)
                     . (appDiffEditPlan .~ Just plan)
                     . (appModalDialog .~ PreviewDialog)
                     . (appRenameInput .~ "")
            RefactorError err ->
              modify $ (appModalDialog .~ ErrorDialog err) . (appRenameInput .~ "")
        Nothing ->
          modify $ (appModalDialog .~ ErrorDialog "No module selected") . (appRenameInput .~ "")
  Vty.KBS -> modify (appRenameInput %~ (\t -> if T.null t then t else T.init t))
  Vty.KChar c -> modify (appRenameInput %~ (`T.snoc` c))
  _ -> pure ()

-- | Toggle multi-select on current declaration for split.
toggleMultiSelect :: EventM ResourceName AppState ()
toggleMultiSelect = do
  st <- get
  case st ^. appActivePane of
    DeclPane ->
      case listSelectedElement (st ^. appDeclList) of
        Just (_, decl) -> do
          let name = diName decl
              selected = st ^. appSelectedDecls
              newSelected = if Set.member name selected
                            then Set.delete name selected
                            else Set.insert name selected
          modify $ (appSelectedDecls .~ newSelected)
                 . (appStatusMessage .~ T.pack (show (Set.size newSelected)) <> " declarations selected")
        Nothing -> pure ()
    ModulePane -> pure ()

-- | Start a split module operation.
startSplit :: EventM ResourceName AppState ()
startSplit = do
  st <- get
  case st ^. appActivePane of
    DeclPane -> do
      let selected = st ^. appSelectedDecls
      if Set.null selected
        then modify (appStatusMessage .~ "Select declarations first (Space to toggle)")
        else modify $ (appModalDialog .~ SplitModuleDialog)
                    . (appModuleInput .~ "")
                    . (appStatusMessage .~ "Enter new module name for split")
    ModulePane ->
      modify (appStatusMessage .~ "Switch to declaration pane first (Tab)")

-- | Handle keys in the split module dialog.
handleSplitKey :: Vty.Key -> EventM ResourceName AppState ()
handleSplitKey key = case key of
  Vty.KEsc -> modify $ (appModalDialog .~ NoDialog) . (appModuleInput .~ "")
  Vty.KEnter -> do
    st <- get
    let newModName = st ^. appModuleInput
    if T.null newModName
      then modify (appStatusMessage .~ "Module name cannot be empty")
      else case st ^. appSelectedModule of
        Just srcMod -> do
          let proj = st ^. appProject
              selected = Set.toList (st ^. appSelectedDecls)
          case splitModule proj srcMod newModName selected of
            RefactorSuccess plan -> do
              let diffs = buildPreviewDiff proj plan
              modify $ (appDiffLines .~ diffs)
                     . (appDiffEditPlan .~ Just plan)
                     . (appModalDialog .~ PreviewDialog)
                     . (appModuleInput .~ "")
                     . (appSelectedDecls .~ Set.empty)
            RefactorError err ->
              modify $ (appModalDialog .~ ErrorDialog err) . (appModuleInput .~ "")
        Nothing ->
          modify $ (appModalDialog .~ ErrorDialog "No module selected") . (appModuleInput .~ "")
  Vty.KBS -> modify (appModuleInput %~ (\t -> if T.null t then t else T.init t))
  Vty.KChar c -> modify (appModuleInput %~ (`T.snoc` c))
  _ -> pure ()

-- | Move declaration down (J key).
reorderDown :: EventM ResourceName AppState ()
reorderDown = do
  st <- get
  case st ^. appActivePane of
    DeclPane ->
      case (st ^. appSelectedModule, listSelectedElement (st ^. appDeclList)) of
        (Just modName, Just (idx, _)) ->
          case Map.lookup modName (projModules (st ^. appProject)) of
            Just mi ->
              case reorderDeclaration mi idx MoveDown of
                RefactorSuccess plan -> applyReorderPlan plan idx 1
                RefactorError err -> modify (appStatusMessage .~ err)
            Nothing -> pure ()
        _ -> pure ()
    ModulePane -> pure ()

-- | Move declaration up (K key).
reorderUp :: EventM ResourceName AppState ()
reorderUp = do
  st <- get
  case st ^. appActivePane of
    DeclPane ->
      case (st ^. appSelectedModule, listSelectedElement (st ^. appDeclList)) of
        (Just modName, Just (idx, _)) ->
          case Map.lookup modName (projModules (st ^. appProject)) of
            Just mi ->
              case reorderDeclaration mi idx MoveUp of
                RefactorSuccess plan -> applyReorderPlan plan idx (-1)
                RefactorError err -> modify (appStatusMessage .~ err)
            Nothing -> pure ()
        _ -> pure ()
    ModulePane -> pure ()

-- | Apply a reorder plan immediately (small, reversible change).
-- The cursor follows the moved declaration to its new position.
applyReorderPlan :: EditPlan -> Int -> Int -> EventM ResourceName AppState ()
applyReorderPlan plan oldIdx delta = do
  st <- get
  let proj = st ^. appProject
      selectedMod = st ^. appSelectedModule
      newIdx = oldIdx + delta
  suspendAndResume $ do
    mapM_ (applyFileEdits proj) (Map.toList (epEdits plan))
    newProj <- parseProject (projRoot proj)
    let newSt = initialState newProj
        -- Rebuild the decl list for the selected module with cursor at newIdx
        declList = case selectedMod >>= \m -> Map.lookup m (projModules newProj) of
          Just mi -> listMoveTo newIdx (list DeclListWidget (Vec.fromList (miDecls mi)) 1)
          Nothing -> newSt ^. appDeclList
    pure $ newSt & appStatusMessage .~ epDescription plan
                 & appActivePane .~ DeclPane
                 & appSelectedModule .~ selectedMod
                 & appDeclList .~ declList

-- | Format the current module file.
formatCurrentModule :: EventM ResourceName AppState ()
formatCurrentModule = do
  st <- get
  let fmtCfg = st ^. appFormatterConfig
  case fcFormatter fmtCfg of
    NoFormatter -> modify (appStatusMessage .~ "No formatter configured (press F to toggle)")
    _ ->
      case st ^. appSelectedModule of
        Just modName ->
          case Map.lookup modName (projModules (st ^. appProject)) of
            Just mi -> do
              let proj = st ^. appProject
              suspendAndResume $ do
                result <- runFormatter fmtCfg (miFilePath mi)
                case result of
                  Right () -> do
                    newProj <- parseProject (projRoot proj)
                    let newSt = initialState newProj
                    pure $ newSt & appStatusMessage .~ "Formatted " <> modName
                  Left err -> pure $ st & appStatusMessage .~ "Format error: " <> err
            Nothing -> modify (appStatusMessage .~ "Module not found")
        Nothing -> modify (appStatusMessage .~ "No module selected")

-- | Toggle formatter on/off.
toggleFormatter :: EventM ResourceName AppState ()
toggleFormatter = do
  st <- get
  let cfg = st ^. appFormatterConfig
      newFormatter = case fcFormatter cfg of
        NoFormatter -> Ormolu  -- default to Ormolu when toggling on
        _           -> NoFormatter
      newCfg = cfg { fcFormatter = newFormatter }
      msg = case newFormatter of
        NoFormatter    -> "Formatter disabled"
        Ormolu         -> "Formatter: ormolu"
        Fourmolu       -> "Formatter: fourmolu"
        StylishHaskell -> "Formatter: stylish-haskell"
  modify $ (appFormatterConfig .~ newCfg)
         . (appStatusMessage .~ msg)
