{-# LANGUAGE OverloadedStrings #-}
module Main where

import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.Exit (exitFailure, exitSuccess)
import Data.IORef

import Haskmunge.Parser (parseProject)
import Haskmunge.Analysis
import Haskmunge.Types

main :: IO ()
main = do
  failures <- newIORef (0 :: Int)
  let assert msg True  = putStrLn $ "  PASS: " ++ msg
      assert msg False = do
        putStrLn $ "  FAIL: " ++ msg
        modifyIORef failures (+1)

  putStrLn "=== Instance Awareness Tests ==="

  proj <- parseProject "/tmp/test-project/src"
  let mods = projModules proj

  case Map.lookup "Foo.Types" mods of
    Nothing -> do
      putStrLn "  FAIL: Foo.Types not found"
      exitFailure
    Just typesMi -> do
      let decls = miDecls typesMi
      putStrLn $ "  Decls in Foo.Types: " ++ show (map (\d -> (diName d, diKind d)) decls)

      -- Find Color
      case filter (\d -> diName d == "Color") decls of
        (colorDecl:_) -> do
          let instances = findAssociatedInstances typesMi colorDecl
          putStrLn $ "  Associated instances for Color: " ++ show (map diName instances)
          assert "Found instance Describable Color" (not (null instances))
          assert "Instance name contains 'Color'"
            (any (\d -> T.isInfixOf "Color" (diName d)) instances)
        [] -> assert "Color decl found" False

      -- Find Describable class
      case filter (\d -> diName d == "Describable") decls of
        (classDecl:_) -> do
          let instances = findAssociatedInstances typesMi classDecl
          putStrLn $ "  Associated instances for Describable: " ++ show (map diName instances)
          assert "Class also finds associated instances" (not (null instances))
        [] -> assert "Describable class found" False

      -- Test isOrphanInstance
      let instanceDecls = filter (\d -> diKind d == InstanceDecl) decls
      putStrLn $ "  Instance decls: " ++ show (map diName instanceDecls)
      case instanceDecls of
        (instDecl:_) -> do
          -- Placing in a module without Color or Describable should be orphan
          let orphan = isOrphanInstance proj instDecl "Foo.Utils"
          putStrLn $ "  Is orphan in Foo.Utils: " ++ show orphan
          -- Note: isOrphanInstance checks the target module's decls
          -- Foo.Utils has 'describe' and 'double', not 'Color' or 'Describable'
          assert "Instance is orphan in Foo.Utils" orphan

          -- Placing in Foo.Types (where Color and Describable are) should NOT be orphan
          let notOrphan = isOrphanInstance proj instDecl "Foo.Types"
          putStrLn $ "  Is orphan in Foo.Types: " ++ show notOrphan
          assert "Instance is not orphan in Foo.Types" (not notOrphan)
        [] -> assert "Instance decls found" False

  failCount <- readIORef failures
  putStrLn $ "\n=== Results: " ++ show failCount ++ " failures ==="
  if failCount > 0 then exitFailure else exitSuccess
