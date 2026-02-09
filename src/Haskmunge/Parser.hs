module Haskmunge.Parser
  ( parseModuleSource
  , parseProject
  , findHaskellFiles
  ) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.List (isPrefixOf)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath ((</>), takeExtension, makeRelative)

import GHC (runGhc, getSessionDynFlags)
import GHC.Driver.Config.Parser (initParserOpts)
import qualified GHC.Parser as Parser
import GHC.Parser.Lexer (P(..), ParseResult(..), initParserState)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Types.SrcLoc (mkRealSrcLoc, GenLocated(..))
import GHC.Data.FastString (mkFastString)
import GHC.Paths (libdir)

import Haskmunge.Types (Project(..), ModuleInfo(..))
import Haskmunge.Analysis (extractModuleInfo)

-- | Parse a single Haskell source file.
parseModuleSource :: FilePath -> IO (Either Text ModuleInfo)
parseModuleSource fp = do
  src <- TIO.readFile fp
  let contents = T.unpack src
  -- Use runGhc to get proper DynFlags
  result <- runGhc (Just libdir) $ do
    dflags <- getSessionDynFlags
    let opts = initParserOpts dflags
        buf = stringToStringBuffer contents
        loc = mkRealSrcLoc (mkFastString fp) 1 1
        pst = initParserState opts buf loc
        parseResult = unP Parser.parseModule pst
    pure $ case parseResult of
      POk _pst (L _ hsmod) ->
        Right (extractModuleInfo fp src hsmod)
      PFailed _pst ->
        Left $ "Failed to parse: " <> T.pack fp
  pure result

-- | Recursively find all .hs files under a directory.
findHaskellFiles :: FilePath -> IO [FilePath]
findHaskellFiles dir = do
  entries <- listDirectory dir
  let validEntries = filter (not . isSkippable) entries
      fullPaths = map (dir </>) validEntries
  files <- concat <$> mapM processEntry fullPaths
  pure files
  where
    isSkippable name =
      "." `isPrefixOf` name
      || name == "dist-newstyle"
      || name == "dist"
      || name == ".stack-work"

    processEntry path = do
      isDir <- doesDirectoryExist path
      if isDir
        then findHaskellFiles path
        else pure [path | takeExtension path == ".hs"]

-- | Parse an entire project by discovering and parsing all .hs files.
parseProject :: FilePath -> IO Project
parseProject root = do
  files <- findHaskellFiles root
  modules <- mapM parseOne files
  let successful = [(miName mi, mi) | Right mi <- modules]
  pure $ Project root (Map.fromList successful)
  where
    parseOne fp = do
      result <- parseModuleSource fp
      case result of
        Left err -> do
          TIO.putStrLn $ "Warning: " <> err
          pure (Left err)
        Right mi ->
          let _ = makeRelative root fp
          in pure (Right mi)
