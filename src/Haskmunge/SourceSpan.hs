module Haskmunge.SourceSpan
  ( extractText
  , deleteRange
  , insertAtLine
  , applyEdits
  , computeDiff
  , trimDiff
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)

import Haskmunge.Types

-- | Extract text from a source range (1-indexed lines, 1-indexed columns).
extractText :: Text -> SourceRange -> Text
extractText src (SourceRange sl sc el ec) =
  let allLines = T.lines src
      selected = take (el - sl + 1) (drop (sl - 1) allLines)
  in case selected of
       []  -> T.empty
       [single] -> T.take (ec - sc + 1) (T.drop (sc - 1) single)
       _ ->
         let first = T.drop (sc - 1) (head selected)
             middle = init (tail selected)
             lastLine = T.take ec (last selected)
         in T.unlines (first : middle) <> lastLine

-- | Delete text at a source range, removing entire lines if the range
-- spans complete lines.
deleteRange :: Text -> SourceRange -> Text
deleteRange src (SourceRange sl sc el ec) =
  let allLines = T.lines src
      n = length allLines
      before = take (sl - 1) allLines
      after  = drop el allLines
      startLine = if sl <= n then allLines !! (sl - 1) else T.empty
      endLine   = if el <= n then allLines !! (el - 1) else T.empty
      prefix = T.take (sc - 1) startLine
      suffix = T.drop ec endLine
      remnant = prefix <> suffix
  in if T.null (T.strip remnant)
       then T.unlines before <> (if null after then T.empty else T.unlines after)
       else T.unlines (before ++ [remnant] ++ after)

-- | Insert text before a given line number (1-indexed).
insertAtLine :: Text -> Int -> Text -> Text
insertAtLine src lineNum newText =
  let allLines = T.lines src
      (before, after) = splitAt (lineNum - 1) allLines
      newLines = T.lines newText
  in T.unlines (before ++ newLines ++ after)

-- | Apply a list of source edits to a text, processing from bottom to top
-- so that earlier ranges remain valid.
applyEdits :: Text -> [SourceEdit] -> Text
applyEdits src edits =
  let sorted = sortBy (comparing (Down . editLine)) edits
  in foldl applyOne src sorted
  where
    editLine (DeleteRange r)    = srStartLine r
    editLine (InsertAt l _)     = l
    editLine (ReplaceRange r _) = srStartLine r

    applyOne s (DeleteRange r)    = deleteRange s r
    applyOne s (InsertAt l t)     = insertAtLine s l t
    applyOne s (ReplaceRange r t) = insertAtLine (deleteRange s r) (srStartLine r) t

-- | Compute a simple line-based diff between two texts.
computeDiff :: Text -> Text -> [DiffLine]
computeDiff old new =
  let oldLines = T.lines old
      newLines = T.lines new
  in lcs oldLines newLines

-- Simple LCS-based diff
lcs :: [Text] -> [Text] -> [DiffLine]
lcs [] []     = []
lcs [] ys     = map DiffAdded ys
lcs xs []     = map DiffRemoved xs
lcs (x:xs) (y:ys)
  | x == y    = DiffSame x : lcs xs ys
  | otherwise =
      -- Greedy: check if x appears soon in ys or y appears soon in xs
      case (elemIndex' x ys, elemIndex' y xs) of
        (Just iy, Just ix)
          | iy <= ix  -> map DiffAdded (take iy ys) ++ DiffSame x : lcs xs (drop (iy + 1) ys)
          | otherwise -> map DiffRemoved (take ix xs) ++ DiffSame y : lcs (drop (ix + 1) xs) ys
        (Just iy, Nothing) -> map DiffAdded (take iy ys) ++ DiffSame x : lcs xs (drop (iy + 1) ys)
        (Nothing, Just ix) -> map DiffRemoved (take ix xs) ++ DiffSame y : lcs (drop (ix + 1) xs) ys
        (Nothing, Nothing) -> DiffRemoved x : DiffAdded y : lcs xs ys

elemIndex' :: Text -> [Text] -> Maybe Int
elemIndex' _ [] = Nothing
elemIndex' t (x:xs)
  | t == x    = Just 0
  | otherwise = fmap (+1) (elemIndex' t xs)

-- | Trim a diff to only show changed lines with a few lines of context,
-- inserting separators between non-adjacent hunks.
trimDiff :: Int -> [DiffLine] -> [DiffLine]
trimDiff ctx dls =
  let indexed = zip [0..] dls
      -- Find indices of all changed lines
      changeIdxs = [i | (i, d) <- indexed, isChange d]
      -- For each line, decide if it's within context range of a change
      inRange i = any (\ci -> abs (i - ci) <= ctx) changeIdxs
      -- Walk through and emit lines or separators
      go _ [] = []
      go lastEmitted ((i, d):rest)
        | isChange d || inRange i =
            let sep = if lastEmitted >= 0 && i > lastEmitted + 1
                      then [DiffSeparator]
                      else []
            in sep ++ [d] ++ go i rest
        | otherwise = go lastEmitted rest
  in if null changeIdxs
       then []  -- no changes at all
       else go (-1) indexed
  where
    isChange (DiffAdded _)   = True
    isChange (DiffRemoved _) = True
    isChange _               = False
