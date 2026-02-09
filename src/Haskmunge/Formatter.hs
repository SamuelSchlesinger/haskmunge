module Haskmunge.Formatter
  ( FormatterConfig(..)
  , Formatter(..)
  , detectFormatter
  , runFormatter
  , defaultFormatterConfig
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (findExecutable, doesFileExist)
import System.Process (readProcessWithExitCode)
import System.Exit (ExitCode(..))

data Formatter = Ormolu | Fourmolu | StylishHaskell | NoFormatter
  deriving (Show, Eq)

data FormatterConfig = FormatterConfig
  { fcFormatter :: !Formatter
  , fcExtraArgs :: ![String]
  } deriving (Show, Eq)

defaultFormatterConfig :: FormatterConfig
defaultFormatterConfig = FormatterConfig NoFormatter []

-- | Detect which formatter is available by checking for config files,
-- then checking PATH.
detectFormatter :: FilePath -> IO Formatter
detectFormatter projectRoot = do
  -- Check for config files first
  hasOrmolu <- doesFileExist (projectRoot ++ "/.ormolu")
  hasFourmolu <- doesFileExist (projectRoot ++ "/fourmolu.yaml")
  hasFourmolu2 <- doesFileExist (projectRoot ++ "/.fourmolu.yaml")
  hasStylish <- doesFileExist (projectRoot ++ "/.stylish-haskell.yaml")
  if hasOrmolu then pure Ormolu
  else if hasFourmolu || hasFourmolu2 then pure Fourmolu
  else if hasStylish then pure StylishHaskell
  else do
    -- Check PATH
    ormoluExe <- findExecutable "ormolu"
    fourmoluExe <- findExecutable "fourmolu"
    stylishExe <- findExecutable "stylish-haskell"
    case (ormoluExe, fourmoluExe, stylishExe) of
      (Just _, _, _)  -> pure Ormolu
      (_, Just _, _)  -> pure Fourmolu
      (_, _, Just _)  -> pure StylishHaskell
      _               -> pure NoFormatter

-- | Run the formatter in-place on a file, capturing stderr.
runFormatter :: FormatterConfig -> FilePath -> IO (Either Text ())
runFormatter cfg fp = case fcFormatter cfg of
  NoFormatter -> pure (Right ())
  formatter -> do
    let (cmd, args) = formatterCommand formatter fp (fcExtraArgs cfg)
    (exitCode, _stdout, stderr) <- readProcessWithExitCode cmd args ""
    case exitCode of
      ExitSuccess   -> pure (Right ())
      ExitFailure _ -> pure (Left (T.pack stderr))

-- | Get the command and arguments for a formatter.
formatterCommand :: Formatter -> FilePath -> [String] -> (String, [String])
formatterCommand Ormolu fp extra = ("ormolu", ["--mode", "inplace"] ++ extra ++ [fp])
formatterCommand Fourmolu fp extra = ("fourmolu", ["--mode", "inplace"] ++ extra ++ [fp])
formatterCommand StylishHaskell fp extra = ("stylish-haskell", ["--inplace"] ++ extra ++ [fp])
formatterCommand NoFormatter _ _ = ("true", [])  -- no-op
