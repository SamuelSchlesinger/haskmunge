{-# LANGUAGE TemplateHaskell #-}
module Haskmunge.TUI.State
  ( AppState(..)
  , ResourceName(..)
  , ActivePane(..)
  , ModalDialog(..)
  , appProject
  , appModuleList
  , appDeclList
  , appActivePane
  , appModalDialog
  , appStatusMessage
  , appSelectedModule
  , appSelectedDecl
  , appModuleInput
  , appTargetModuleIdx
  , appDiffLines
  , appDiffEditPlan
  , appDepEntries
  , appDepEntryIdx
  , appPendingMove
  , appSelectedDecls
  , appRenameInput
  , appFormatterConfig
  , initialState
  ) where

import Lens.Micro.TH (makeLenses)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Brick.Widgets.List (GenericList, list)
import qualified Data.Vector as Vec

import Haskmunge.Types
import Haskmunge.Formatter (FormatterConfig, defaultFormatterConfig)

data ResourceName
  = ModuleListWidget
  | DeclListWidget
  | ModuleInputWidget
  | TargetModuleListWidget
  | PreviewViewport
  deriving (Show, Eq, Ord)

data ActivePane
  = ModulePane
  | DeclPane
  deriving (Show, Eq)

data ModalDialog
  = NoDialog
  | MoveTargetDialog
  | CreateModuleDialog
  | MergeTargetDialog
  | PreviewDialog
  | ErrorDialog Text
  | HelpDialog
  | DepResolutionDialog
  | CompileResultDialog Text
  | CycleWarningDialog [ModuleName]
  | RenameModuleDialog
  | SplitModuleDialog
  deriving (Show, Eq)

data AppState = AppState
  { _appProject        :: !Project
  , _appModuleList     :: !(GenericList ResourceName Vec.Vector ModuleName)
  , _appDeclList       :: !(GenericList ResourceName Vec.Vector DeclInfo)
  , _appActivePane     :: !ActivePane
  , _appModalDialog    :: !ModalDialog
  , _appStatusMessage  :: !Text
  , _appSelectedModule :: !(Maybe ModuleName)
  , _appSelectedDecl   :: !(Maybe DeclInfo)
  , _appModuleInput    :: !Text
  , _appTargetModuleIdx :: !(GenericList ResourceName Vec.Vector ModuleName)
  , _appDiffLines      :: ![DiffLine]
  , _appDiffEditPlan   :: !(Maybe EditPlan)
  , _appDepEntries     :: ![DepEntry]
  , _appDepEntryIdx    :: !Int
  , _appPendingMove    :: !(Maybe PendingMove)
  , _appSelectedDecls  :: !(Set.Set Text)  -- multi-select for split
  , _appRenameInput    :: !Text
  , _appFormatterConfig :: !FormatterConfig
  }

makeLenses ''AppState

-- | Create initial app state from a parsed project.
initialState :: Project -> AppState
initialState proj =
  let modNames = Map.keys (projModules proj)
      modList = list ModuleListWidget (Vec.fromList modNames) 1
      targetList = list TargetModuleListWidget (Vec.fromList modNames) 1
      -- Pre-select the first module and populate its decls
      (firstMod, firstDecls, statusMsg) = case modNames of
        (m:_) -> case Map.lookup m (projModules proj) of
          Just mi -> ( Just m
                     , list DeclListWidget (Vec.fromList (miDecls mi)) 1
                     , m <> " (" <> showT (length (miDecls mi)) <> " declarations) - Press ? for help"
                     )
          Nothing -> (Nothing, list DeclListWidget Vec.empty 1, "Press ? for help")
        [] -> (Nothing, list DeclListWidget Vec.empty 1, "No modules found - Press ? for help")
  in AppState
    { _appProject        = proj
    , _appModuleList     = modList
    , _appDeclList       = firstDecls
    , _appActivePane     = ModulePane
    , _appModalDialog    = NoDialog
    , _appStatusMessage  = statusMsg
    , _appSelectedModule = firstMod
    , _appSelectedDecl   = Nothing
    , _appModuleInput    = ""
    , _appTargetModuleIdx = targetList
    , _appDiffLines      = []
    , _appDiffEditPlan   = Nothing
    , _appDepEntries     = []
    , _appDepEntryIdx    = 0
    , _appPendingMove    = Nothing
    , _appSelectedDecls  = Set.empty
    , _appRenameInput    = ""
    , _appFormatterConfig = defaultFormatterConfig
    }

showT :: Show a => a -> Text
showT = T.pack . show
