module Main where

import Options.Applicative
import System.Directory (doesDirectoryExist)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import Haskmunge.Parser (parseProject)
import Haskmunge.TUI (runAppWithFormatter)
import Haskmunge.Formatter (detectFormatter, FormatterConfig(..))

data Options = Options
  { optProjectDir :: FilePath
  }

optionsParser :: Parser Options
optionsParser = Options
  <$> argument str
      ( metavar "PROJECT_DIR"
     <> help "Path to the Haskell project directory"
      )

main :: IO ()
main = do
  opts <- execParser $ info (optionsParser <**> helper)
    ( fullDesc
   <> progDesc "Interactive Haskell module refactoring TUI"
   <> header "haskmunge - restructure your Haskell modules"
    )
  let dir = optProjectDir opts
  exists <- doesDirectoryExist dir
  if not exists
    then TIO.putStrLn $ "Error: directory does not exist: " <> T.pack dir
    else do
      proj <- parseProject dir
      formatter <- detectFormatter dir
      let fmtCfg = FormatterConfig formatter []
      _ <- runAppWithFormatter proj (Just fmtCfg)
      pure ()
