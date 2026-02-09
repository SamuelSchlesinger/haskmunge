module Haskmunge.TUI.Widgets
  ( renderDiffPreview
  , renderHelp
  ) where

import Brick
import Brick.Widgets.Border (borderWithLabel)
import qualified Data.Text as T

import Haskmunge.Types (DiffLine(..))

-- | Render a diff preview with color coding.
renderDiffPreview :: [DiffLine] -> Widget n
renderDiffPreview [] = txt "(no changes)"
renderDiffPreview dls = vBox (map renderDiffLine dls)

renderDiffLine :: DiffLine -> Widget n
renderDiffLine (DiffSame t)       = txt ("  " <> t)
renderDiffLine (DiffAdded t)      = withAttr addedAttr   $ txt ("+ " <> t)
renderDiffLine (DiffRemoved t)    = withAttr removedAttr $ txt ("- " <> t)
renderDiffLine DiffSeparator      = withAttr sepAttr     $ txt "  ~~~"
renderDiffLine (DiffFileHeader f) = withAttr fileAttr    $ txt ("--- " <> f)

addedAttr :: AttrName
addedAttr = attrName "diff" <> attrName "added"

removedAttr :: AttrName
removedAttr = attrName "diff" <> attrName "removed"

sepAttr :: AttrName
sepAttr = attrName "diff" <> attrName "separator"

fileAttr :: AttrName
fileAttr = attrName "diff" <> attrName "file"

-- | Render the help overlay.
renderHelp :: Widget n
renderHelp =
  let helpLines =
        [ "Haskmunge - Haskell Module Refactoring TUI"
        , ""
        , "Navigation:"
        , "  Tab        Switch between module and declaration panes"
        , "  j / Down   Move selection down"
        , "  k / Up     Move selection up"
        , ""
        , "Actions:"
        , "  m          Move selected declaration to another module"
        , "  n          Create a new module"
        , "  M          Merge selected module into another"
        , "  r          Rename module (in module pane)"
        , "  Space      Toggle multi-select (in decl pane)"
        , "  s          Split selected decls into new module"
        , "  J / K      Reorder declaration down / up"
        , "  c          Check compilation (cabal build)"
        , "  f          Format current module"
        , "  F          Toggle formatter on/off"
        , ""
        , "Dialogs:"
        , "  Enter      Confirm / apply"
        , "  Esc        Cancel / close / quit"
        , ""
        , "  ?          Show this help"
        ]
  in borderWithLabel (str " Help ") $
     hLimit 60 $ vLimit 20 $
     vBox (map (txt . T.pack) helpLines)
