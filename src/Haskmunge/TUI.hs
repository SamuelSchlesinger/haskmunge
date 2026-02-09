module Haskmunge.TUI
  ( runApp
  , runAppWithFormatter
  ) where

import Brick
import Brick.Widgets.List (listSelectedFocusedAttr)
import qualified Graphics.Vty as Vty
import qualified Graphics.Vty.CrossPlatform as VtyCross

import Haskmunge.Types (Project)
import Haskmunge.TUI.State
import Haskmunge.TUI.Draw (drawUI)
import Haskmunge.TUI.Events (handleEvent)
import Haskmunge.Formatter (FormatterConfig)

-- | The Brick application definition.
app :: App AppState e ResourceName
app = App
  { appDraw         = drawUI
  , appChooseCursor = neverShowCursor
  , appHandleEvent  = handleEvent
  , appStartEvent   = pure ()
  , appAttrMap      = const theAttrMap
  }

-- | Attribute map for the TUI.
theAttrMap :: AttrMap
theAttrMap = attrMap Vty.defAttr
  [ (attrName "selected",                    Vty.withStyle (Vty.withForeColor Vty.defAttr Vty.cyan) Vty.bold)
  , (listSelectedFocusedAttr,                Vty.withStyle (Vty.withForeColor Vty.defAttr Vty.cyan) Vty.bold)
  , (attrName "diff" <> attrName "added",    Vty.withForeColor Vty.defAttr Vty.green)
  , (attrName "diff" <> attrName "removed",  Vty.withForeColor Vty.defAttr Vty.red)
  , (attrName "diff" <> attrName "file",     Vty.withStyle (Vty.withForeColor Vty.defAttr Vty.yellow) Vty.bold)
  , (attrName "diff" <> attrName "separator", Vty.withForeColor Vty.defAttr (Vty.Color240 243))
  , (attrName "warning",                     Vty.withForeColor Vty.defAttr Vty.yellow)
  ]

-- | Run the TUI application.
runApp :: Project -> IO AppState
runApp proj = runAppWithFormatter proj Nothing

-- | Run the TUI application with optional formatter config.
runAppWithFormatter :: Project -> Maybe FormatterConfig -> IO AppState
runAppWithFormatter proj mFmtCfg = do
  let buildVty = VtyCross.mkVty Vty.defaultConfig
      st0 = initialState proj
      st = case mFmtCfg of
        Just cfg -> st0 { _appFormatterConfig = cfg }
        Nothing  -> st0
  initialVty <- buildVty
  customMain initialVty buildVty Nothing app st
