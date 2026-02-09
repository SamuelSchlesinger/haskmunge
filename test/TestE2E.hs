{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
module Main where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Exit (exitFailure, exitSuccess)
import System.Directory (createDirectoryIfMissing, renameFile, doesFileExist, removeFile)
import System.FilePath (takeDirectory)
import System.Process (callCommand)
import Data.IORef
import Control.Exception (catch, SomeException)

import Haskmunge.Parser (parseProject)
import Haskmunge.Refactor
import Haskmunge.SourceSpan (applyEdits)
import Haskmunge.Types

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let assert msg True  = putStrLn $ "  PASS: " ++ msg
      assert msg False = do
        putStrLn $ "  FAIL: " ++ msg
        modifyIORef failures (+1)

  let reset = do
        callCommand "git -C /tmp/test-project checkout . 2>/dev/null"
        removeFile "/tmp/test-project/src/Foo/Math.hs" `catch` \(_ :: SomeException) -> pure ()
        removeFile "/tmp/test-project/src/Foo/Helpers.hs" `catch` \(_ :: SomeException) -> pure ()

  reset

  putStrLn "=== E2E Test: Split Module ==="
  do
    proj <- parseProject "/tmp/test-project/src"
    case splitModule proj "Foo.Utils" "Foo.Math" ["double"] of
      RefactorSuccess plan -> do
        mapM_ (applyFileEditsIO proj) (Map.toList (epEdits plan))
        mapM_ (\(old, new) -> do
          createDirectoryIfMissing True (takeDirectory new)
          renameFile old new
          ) (Map.toList (epFileRenames plan))

        mathExists <- doesFileExist "/tmp/test-project/src/Foo/Math.hs"
        assert "Foo/Math.hs created" mathExists

        if mathExists then do
          content <- TIO.readFile "/tmp/test-project/src/Foo/Math.hs"
          assert "New module has module header" (T.isInfixOf "module Foo.Math" content)
          assert "New module has double" (T.isInfixOf "double" content)
        else pure ()

        utilsContent <- TIO.readFile "/tmp/test-project/src/Foo/Utils.hs"
        assert "double removed from Utils" (not (T.isInfixOf "double x = x * 2" utilsContent))
        assert "describe still in Utils" (T.isInfixOf "describe" utilsContent)

        proj2 <- parseProject "/tmp/test-project/src"
        assert "Reparse finds Foo.Math" (Map.member "Foo.Math" (projModules proj2))
      RefactorError err -> assert ("split should succeed: " ++ T.unpack err) False

  reset

  putStrLn "\n=== E2E Test: Declaration Reorder ==="
  do
    proj <- parseProject "/tmp/test-project/src"
    case Map.lookup "Foo.Utils" (projModules proj) of
      Just utilsMi -> do
        let declOrder = map diName (miDecls utilsMi)
        putStrLn $ "  Before: " ++ show declOrder
        case reorderDeclaration utilsMi 0 MoveDown of
          RefactorSuccess plan -> do
            mapM_ (applyFileEditsIO proj) (Map.toList (epEdits plan))
            proj2 <- parseProject "/tmp/test-project/src"
            case Map.lookup "Foo.Utils" (projModules proj2) of
              Just utilsMi2 -> do
                let newOrder = map diName (miDecls utilsMi2)
                putStrLn $ "  After: " ++ show newOrder
                assert "Order swapped" (newOrder == ["double", "describe"])
              Nothing -> assert "Reparse Foo.Utils" False
          RefactorError err -> assert ("reorder should succeed: " ++ T.unpack err) False
      Nothing -> assert "Foo.Utils found" False

  reset

  putStrLn "\n=== E2E Test: Module Rename ==="
  do
    proj <- parseProject "/tmp/test-project/src"
    case renameModule proj "Foo.Utils" "Foo.Helpers" of
      RefactorSuccess plan -> do
        mapM_ (applyFileEditsIO proj) (Map.toList (epEdits plan))
        mapM_ (\(old, new) -> do
          createDirectoryIfMissing True (takeDirectory new)
          renameFile old new
          ) (Map.toList (epFileRenames plan))

        helpersExists <- doesFileExist "/tmp/test-project/src/Foo/Helpers.hs"
        utilsExists <- doesFileExist "/tmp/test-project/src/Foo/Utils.hs"
        assert "Helpers.hs exists" helpersExists
        assert "Utils.hs removed (renamed)" (not utilsExists)

        if helpersExists then do
          content <- TIO.readFile "/tmp/test-project/src/Foo/Helpers.hs"
          putStrLn $ "  Helpers.hs:\n" ++ T.unpack content
          assert "Module declaration updated" (T.isInfixOf "Foo.Helpers" content)
        else pure ()

        mainContent <- TIO.readFile "/tmp/test-project/src/Main.hs"
        putStrLn $ "  Main.hs:\n" ++ T.unpack mainContent
        assert "Main imports Foo.Helpers" (T.isInfixOf "Foo.Helpers" mainContent)
        assert "Main no longer imports Foo.Utils" (not (T.isInfixOf "Foo.Utils" mainContent))

        proj2 <- parseProject "/tmp/test-project/src"
        assert "Reparse finds Foo.Helpers" (Map.member "Foo.Helpers" (projModules proj2))
        assert "Reparse no longer has Foo.Utils" (not (Map.member "Foo.Utils" (projModules proj2)))
      RefactorError err -> assert ("rename should succeed: " ++ T.unpack err) False

  reset

  failCount <- readIORef failures
  putStrLn $ "\n=== E2E Results: " ++ show failCount ++ " failures ==="
  if failCount > 0 then exitFailure else exitSuccess

applyFileEditsIO :: Project -> (FilePath, [SourceEdit]) -> IO ()
applyFileEditsIO proj (fp, edits) = do
  let original = case findModByPath proj fp of
        Just mi -> miSource mi
        Nothing -> ""
  let modified = applyEdits original edits
  createDirectoryIfMissing True (takeDirectory fp)
  TIO.writeFile fp modified

findModByPath :: Project -> FilePath -> Maybe ModuleInfo
findModByPath p path =
  let mods = Map.elems (projModules p)
  in case filter (\mi -> miFilePath mi == path) mods of
       (m:_) -> Just m
       []    -> Nothing
