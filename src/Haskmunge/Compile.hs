module Haskmunge.Compile
  ( checkCompilation
  , CompileResult(..)
  , findCabalFile
  , addModuleToCabal
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Process (CreateProcess(..), proc, readCreateProcessWithExitCode)
import System.Exit (ExitCode(..))
import System.Directory (doesFileExist, doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeExtension, takeDirectory)

data CompileResult
  = CompileSuccess
  | CompileFailure Text
  deriving (Show, Eq)

-- | Try to compile the project by detecting the build tool.
checkCompilation :: FilePath -> IO CompileResult
checkCompilation projectRoot = do
  hasCabal <- hasCabalFile projectRoot
  hasStack <- doesFileExist (projectRoot </> "stack.yaml")
  if hasCabal
    then runBuildInDir projectRoot "cabal" ["build"]
    else if hasStack
      then runBuildInDir projectRoot "stack" ["build"]
      else runBuildInDir projectRoot "ghc" ["-fno-code", "-isrc", "*.hs"]

-- | Check if there's a .cabal file in the project root.
hasCabalFile :: FilePath -> IO Bool
hasCabalFile dir = do
  entries <- listDirectory dir
  pure $ any (\e -> takeExtension e == ".cabal") entries

-- | Run a build command in a specific directory and return the result.
runBuildInDir :: FilePath -> String -> [String] -> IO CompileResult
runBuildInDir workDir cmd args = do
  let cp = (proc cmd args) { cwd = Just workDir }
  (exitCode, _stdout, stderr) <- readCreateProcessWithExitCode cp ""
  case exitCode of
    ExitSuccess -> pure CompileSuccess
    ExitFailure _ -> pure $ CompileFailure (T.pack stderr)

-- | Walk up from the given directory looking for a .cabal file.
findCabalFile :: FilePath -> IO (Maybe FilePath)
findCabalFile dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure Nothing
    else do
      entries <- listDirectory dir
      let cabals = filter (\e -> takeExtension e == ".cabal") entries
      case cabals of
        (c:_) -> pure (Just (dir </> c))
        [] ->
          let parent = takeDirectory dir
          in if parent == dir
               then pure Nothing
               else findCabalFile parent

-- | Add a module name to the first exposed-modules or other-modules list
-- found in the cabal file.
addModuleToCabal :: FilePath -> Text -> IO ()
addModuleToCabal root modName = do
  mcabal <- findCabalFile root
  case mcabal of
    Nothing -> pure ()
    Just cabalPath -> do
      content <- TIO.readFile cabalPath
      let ls = T.lines content
          updated = insertModule modName ls
      TIO.writeFile cabalPath (T.unlines updated)

-- | Insert a module name after the last entry in the first
-- exposed-modules or other-modules block found.
insertModule :: Text -> [Text] -> [Text]
insertModule modName ls =
  case findModuleBlock 0 ls of
    Nothing -> ls
    Just blockStart ->
      let indent = detectIndent (drop (blockStart + 1) ls)
          lastIdx = findLastContinuation (blockStart + 1) ls
          newLine = indent <> modName
      in take (lastIdx + 1) ls ++ [newLine] ++ drop (lastIdx + 1) ls

-- | Find the line index of the first "exposed-modules:" or "other-modules:" header.
findModuleBlock :: Int -> [Text] -> Maybe Int
findModuleBlock _ [] = Nothing
findModuleBlock i (l:rest)
  | isModuleHeader l = Just i
  | otherwise = findModuleBlock (i + 1) rest
  where
    isModuleHeader t =
      let stripped = T.stripStart t
      in T.isPrefixOf "exposed-modules:" stripped || T.isPrefixOf "other-modules:" stripped

-- | Detect the indentation used by lines following a module list header.
detectIndent :: [Text] -> Text
detectIndent [] = "        "
detectIndent (l:_)
  | T.null l = "        "
  | otherwise = T.takeWhile (== ' ') l

-- | Find the index of the last continuation line (indented module name)
-- after a module list header.
findLastContinuation :: Int -> [Text] -> Int
findLastContinuation startIdx ls =
  go (startIdx - 1) startIdx ls
  where
    go lastGood _ [] = lastGood
    go lastGood i (l:rest)
      | i < startIdx = go lastGood (i + 1) rest
      | isContinuation l = go i (i + 1) rest
      | otherwise = lastGood
    isContinuation t =
      not (T.null t) && T.head t == ' ' && not (T.null (T.stripStart t))
        && not (isKeyword (T.stripStart t))
    isKeyword t = any (`T.isPrefixOf` t)
      [ "build-depends:", "hs-source-dirs:", "default-language:"
      , "default-extensions:", "ghc-options:", "other-modules:"
      , "exposed-modules:", "import:", "main-is:" ]
