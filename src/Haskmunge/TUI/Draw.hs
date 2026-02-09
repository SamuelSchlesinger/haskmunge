module Haskmunge.TUI.Draw
  ( drawUI
  ) where

import Brick
import Brick.Widgets.List
import Brick.Widgets.Border
import Brick.Widgets.Center (hCenter, centerLayer)
import qualified Data.Text as T
import qualified Data.Set as Set
import Lens.Micro ((^.))

import Haskmunge.Types
import Haskmunge.TUI.State
import Haskmunge.TUI.Widgets (renderDiffPreview, renderHelp)
import Haskmunge.Formatter (FormatterConfig(..), Formatter(..))

-- | Main draw function.
drawUI :: AppState -> [Widget ResourceName]
drawUI st = modalLayer st ++ [mainUI st]

-- | The main two-pane layout.
mainUI :: AppState -> Widget ResourceName
mainUI st =
  vBox
    [ hBox
        [ hLimitPercent 40 (modulePane st)
        , vBorder
        , declPane st
        ]
    , hBorder
    , statusBar st
    ]

-- | Left pane: module list.
modulePane :: AppState -> Widget ResourceName
modulePane st =
  let isFocused = st ^. appActivePane == ModulePane
      title = if isFocused then " Modules [*] " else " Modules "
  in borderWithLabel (str title) $
     renderList renderModuleItem isFocused (st ^. appModuleList)

renderModuleItem :: Bool -> ModuleName -> Widget ResourceName
renderModuleItem selected name =
  let w = txt name
  in if selected then withAttr selectedAttr w else w

-- | Right pane: declaration list.
declPane :: AppState -> Widget ResourceName
declPane st =
  let isFocused = st ^. appActivePane == DeclPane
      selectedDecls = st ^. appSelectedDecls
      title = case st ^. appSelectedModule of
        Just m  -> " Declarations: " ++ T.unpack m ++ " " ++
                   (if isFocused then "[*] " else "")
        Nothing -> " Declarations "
  in borderWithLabel (str title) $
     renderList (renderDeclItem selectedDecls) isFocused (st ^. appDeclList)

renderDeclItem :: Set.Set T.Text -> Bool -> DeclInfo -> Widget ResourceName
renderDeclItem selectedDecls selected di =
  let kindStr = case diKind di of
        FunctionDecl   -> "fn  "
        DataDecl       -> "dat "
        NewtypeDecl    -> "new "
        TypeSynDecl    -> "typ "
        ClassDecl      -> "cls "
        InstanceDecl   -> "ins "
        TypeFamilyDecl -> "fam "
        PatternSynDecl -> "pat "
        ForeignDecl    -> "for "
        DefaultDecl    -> "def "
        OtherDecl      -> "??? "
      multiSelectMark = if Set.member (diName di) selectedDecls then "[x] " else "    "
      w = txt (multiSelectMark <> T.pack kindStr <> diName di)
  in if selected then withAttr selectedAttr w else w

-- | Bottom status bar.
statusBar :: AppState -> Widget ResourceName
statusBar st =
  let fmtStatus = case fcFormatter (st ^. appFormatterConfig) of
        NoFormatter    -> ""
        Ormolu         -> " [ormolu]"
        Fourmolu       -> " [fourmolu]"
        StylishHaskell -> " [stylish]"
  in hBox
    [ padRight Max $ txt (st ^. appStatusMessage)
    , txt $ " m:move r:rename s:split n:new M:merge c:check f:fmt ?:help" <> fmtStatus <> " "
    ]

-- | Modal dialog layer.
modalLayer :: AppState -> [Widget ResourceName]
modalLayer st = case st ^. appModalDialog of
  NoDialog -> []
  MoveTargetDialog -> [centerLayer $ moveTargetModal st]
  CreateModuleDialog -> [centerLayer $ createModuleModal st]
  MergeTargetDialog -> [centerLayer $ mergeTargetModal st]
  PreviewDialog -> [centerLayer $ previewModal st]
  ErrorDialog msg -> [centerLayer $ errorModal msg]
  HelpDialog -> [centerLayer $ renderHelp]
  DepResolutionDialog -> [centerLayer $ depResolutionModal st]
  CompileResultDialog msg -> [centerLayer $ compileResultModal msg]
  CycleWarningDialog path -> [centerLayer $ cycleWarningModal path]
  RenameModuleDialog -> [centerLayer $ renameModuleModal st]
  SplitModuleDialog -> [centerLayer $ splitModuleModal st]

-- | Modal for selecting a target module for move.
moveTargetModal :: AppState -> Widget ResourceName
moveTargetModal st =
  borderWithLabel (str " Move to module ") $
  hLimit 60 $ vLimit 20 $
  vBox
    [ renderList renderModuleItem True (st ^. appTargetModuleIdx)
    , hBorder
    , hCenter $ txt "Enter: select  Esc: cancel"
    ]

-- | Modal for entering a new module name.
createModuleModal :: AppState -> Widget ResourceName
createModuleModal st =
  borderWithLabel (str " Create new module ") $
  hLimit 60 $ vLimit 5 $
  vBox
    [ txt "Module name: " <+> txt (st ^. appModuleInput) <+> txt "_"
    , hBorder
    , hCenter $ txt "Enter: create  Esc: cancel"
    ]

-- | Modal for selecting a merge target.
mergeTargetModal :: AppState -> Widget ResourceName
mergeTargetModal st =
  borderWithLabel (str " Merge into module ") $
  hLimit 60 $ vLimit 20 $
  vBox
    [ renderList renderModuleItem True (st ^. appTargetModuleIdx)
    , hBorder
    , hCenter $ txt "Enter: select  Esc: cancel"
    ]

-- | Modal for previewing a diff.
previewModal :: AppState -> Widget ResourceName
previewModal st =
  borderWithLabel (str " Preview changes ") $
  hLimit 80 $ vLimit 30 $
  vBox
    [ viewport PreviewViewport Vertical $ renderDiffPreview (st ^. appDiffLines)
    , hBorder
    , hCenter $ txt "Enter: apply  Esc: cancel"
    ]

-- | Modal for displaying an error.
errorModal :: T.Text -> Widget ResourceName
errorModal msg =
  borderWithLabel (str " Error ") $
  hLimit 60 $ vLimit 5 $
  vBox
    [ hCenter $ txt msg
    , hBorder
    , hCenter $ txt "Esc: close"
    ]

-- | Modal for dependency resolution.
depResolutionModal :: AppState -> Widget ResourceName
depResolutionModal st =
  let entries = st ^. appDepEntries
      idx = st ^. appDepEntryIdx
      pending = st ^. appPendingMove
      headerTxt = case pending of
        Just pm -> "Moving " <> pmDeclName pm <> " from " <> pmSrcModule pm <> " to " <> pmTgtModule pm
        Nothing -> "Dependency Resolution"
  in borderWithLabel (str " Dependency Resolution ") $
     hLimit 60 $ vLimit (length entries + 8) $
     vBox
       [ padBottom (Pad 1) $ txt headerTxt
       , txt "Dependencies found:"
       , vBox (zipWith (renderDepEntry idx) [0..] entries)
       , hBorder
       , hCenter $ txt "j/k: navigate  Space: cycle choice  Enter: confirm  Esc: cancel"
       ]

renderDepEntry :: Int -> Int -> DepEntry -> Widget ResourceName
renderDepEntry selectedIdx idx entry =
  let kindStr = case deKind entry of
        FunctionDecl   -> "fn  "
        DataDecl       -> "dat "
        NewtypeDecl    -> "new "
        TypeSynDecl    -> "typ "
        ClassDecl      -> "cls "
        InstanceDecl   -> "ins "
        TypeFamilyDecl -> "fam "
        PatternSynDecl -> "pat "
        ForeignDecl    -> "for "
        DefaultDecl    -> "def "
        OtherDecl      -> "??? "
      choiceStr = case deChoice entry of
        MoveTogether -> "[Move together]"
        AddImport    -> "[Add import]"
        SkipDep      -> "[Skip]"
      marker = if selectedIdx == idx then " > " else "   "
      warningPart = case deWarning entry of
        Just wt -> withAttr warningAttr (txt ("  !! " <> wt))
        Nothing -> emptyWidget
      mainPart = txt (marker <> T.pack kindStr <> deName entry <> "  " <> choiceStr)
      w = mainPart <+> warningPart
  in if selectedIdx == idx then withAttr selectedAttr mainPart <+> warningPart else w

-- | Modal for displaying compile results.
compileResultModal :: T.Text -> Widget ResourceName
compileResultModal msg =
  borderWithLabel (str " Compile Check ") $
  hLimit 80 $ vLimit 25 $
  vBox
    [ viewport PreviewViewport Vertical $ txt msg
    , hBorder
    , hCenter $ txt "Esc: close"
    ]

-- | Modal for renaming a module.
renameModuleModal :: AppState -> Widget ResourceName
renameModuleModal st =
  let currentName = case st ^. appSelectedModule of
        Just m  -> m
        Nothing -> ""
  in borderWithLabel (str " Rename module ") $
     hLimit 60 $ vLimit 7 $
     vBox
       [ txt $ "Current: " <> currentName
       , txt "New name: " <+> txt (st ^. appRenameInput) <+> txt "_"
       , hBorder
       , hCenter $ txt "Enter: rename  Esc: cancel"
       ]

-- | Modal for entering new module name for split.
splitModuleModal :: AppState -> Widget ResourceName
splitModuleModal st =
  let numSelected = Set.size (st ^. appSelectedDecls)
  in borderWithLabel (str " Split module ") $
     hLimit 60 $ vLimit 7 $
     vBox
       [ txt $ T.pack (show numSelected) <> " declarations selected"
       , txt "New module name: " <+> txt (st ^. appModuleInput) <+> txt "_"
       , hBorder
       , hCenter $ txt "Enter: split  Esc: cancel"
       ]

-- | Modal for cycle warning.
cycleWarningModal :: [T.Text] -> Widget ResourceName
cycleWarningModal path =
  let cyclePath = T.intercalate " → " (path ++ take 1 path)
  in borderWithLabel (str " Warning: Circular Dependency ") $
     hLimit 60 $ vLimit 8 $
     vBox
       [ padBottom (Pad 1) $ txt "This move would create a circular dependency:"
       , padBottom (Pad 1) $ txt cyclePath
       , hBorder
       , hCenter $ txt "Enter: proceed anyway  Esc: cancel"
       ]

-- | Attribute for selected items.
selectedAttr :: AttrName
selectedAttr = attrName "selected"

-- | Attribute for warning text.
warningAttr :: AttrName
warningAttr = attrName "warning"
