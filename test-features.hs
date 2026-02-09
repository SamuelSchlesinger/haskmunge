#!/usr/bin/env cabal
-- cabal: build-depends: base, haskmunge, text, containers

{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Exit (exitFailure, exitSuccess)

import Haskmunge.Parser (parseProject)
import Haskmunge.Analysis
import Haskmunge.Refactor
import Haskmunge.DepGraph
import Haskmunge.Formatter
import Haskmunge.Types

main :: IO ()
main = do
  putStrLn "=== Haskmunge Feature Tests ==="

  -- Parse test project
  putStrLn "\n--- Parsing test project ---"
  proj <- parseProject "/tmp/test-project/src"
  let mods = projModules proj
  putStrLn $ "Parsed " ++ show (Map.size mods) ++ " modules: " ++ show (Map.keys mods)

  let allPassed = True

  -- Test 1: QualifiedRef type and extraction
  putStrLn "\n=== Test 1: Qualified Name Handling ==="
  case Map.lookup "Foo.Utils" mods of
    Just utilsMi -> do
      let decls = miDecls utilsMi
      putStrLn $ "  Decls in Foo.Utils: " ++ show (map diName decls)
      case filter (\d -> diName d == "describe") decls of
        (descDecl:_) -> do
          case lookupRawDecl utilsMi descDecl of
            Just rawD -> do
              let refs = extractFreeRefs rawD
              putStrLn $ "  Free refs in 'describe': " ++ show (Set.toList refs)
              let qualRefs = Set.filter (\r -> qrQualifier r /= Nothing) refs
              let unqualRefs = Set.filter (\r -> qrQualifier r == Nothing) refs
              putStrLn $ "  Qualified refs: " ++ show (Set.toList qualRefs)
              putStrLn $ "  Unqualified refs: " ++ show (Set.size unqualRefs) ++ " total"
              -- 'show' should be among free names but should NOT be a qualified ref
              let showRef = Set.filter (\r -> qrName r == "show") refs
              putStrLn $ "  'show' refs: " ++ show (Set.toList showRef)
              -- 'size' should be unqualified
              let sizeRef = Set.filter (\r -> qrName r == "size") refs
              putStrLn $ "  'size' refs: " ++ show (Set.toList sizeRef)
            Nothing -> putStrLn "  ERROR: Could not find raw decl for 'describe'"
        [] -> putStrLn "  ERROR: 'describe' not found in Foo.Utils"
    Nothing -> putStrLn "  ERROR: Foo.Utils not found"

  -- Test 1b: findAllDeps should only report real deps
  putStrLn "\n  Testing findAllDeps..."
  case Map.lookup "Foo.Utils" mods of
    Just utilsMi -> do
      case filter (\d -> diName d == "describe") (miDecls utilsMi) of
        (descDecl:_) -> do
          let allDeps = findAllDeps proj utilsMi descDecl
          putStrLn $ "  All deps of 'describe': " ++ show [(m, diName d) | (m, d) <- allDeps]
          -- Should find 'Color' and 'size' from Foo.Types, NOT 'show' from Prelude
          let depNames = map (diName . snd) allDeps
          if "show" `elem` depNames
            then putStrLn "  WARN: 'show' found as dependency (Prelude leak)"
            else putStrLn "  OK: 'show' not reported as dependency"
          if "size" `elem` depNames
            then putStrLn "  OK: 'size' found as dependency"
            else putStrLn "  WARN: 'size' not found as dependency"
        [] -> putStrLn "  ERROR: describe not found"
    Nothing -> putStrLn "  ERROR: Foo.Utils not found"

  -- Test 2: Circular dependency detection
  putStrLn "\n=== Test 2: Circular Dependency Prevention ==="
  let graph = buildDepGraph proj
  putStrLn $ "  Dep graph: " ++ show (Map.map Set.toList graph)
  -- Simulate: moving 'describe' from Foo.Utils to Foo.Types with AddImport
  -- Foo.Utils imports Foo.Types, and if Foo.Types then imports Foo.Utils, cycle!
  let cycleResult = checkMoveForCycles proj "Foo.Utils" "Foo.Types"
                      [("size", AddImport)]
  putStrLn $ "  Move describe→Foo.Types with AddImport of 'size': " ++ show cycleResult
  case cycleResult of
    NoCycle -> putStrLn "  OK: No cycle (size is already in Foo.Types)"
    CycleFound path -> putStrLn $ "  Cycle found: " ++ show path

  -- Test creating actual cycle: move 'double' from Foo.Utils to Foo.Types,
  -- then the target (Foo.Types) would need to import from Foo.Utils
  let cycleResult2 = checkMoveForCycles proj "Foo.Utils" "Main"
                       [("Color", AddImport)]
  putStrLn $ "  Move to Main with AddImport of 'Color': " ++ show cycleResult2

  -- Test 3: Instance awareness
  putStrLn "\n=== Test 3: Instance Awareness ==="
  case Map.lookup "Foo.Types" mods of
    Just typesMi -> do
      case filter (\d -> diName d == "Color") (miDecls typesMi) of
        (colorDecl:_) -> do
          let instances = findAssociatedInstances typesMi colorDecl
          putStrLn $ "  Associated instances for 'Color': " ++ show (map diName instances)
          -- The test project has `deriving (Show, Eq)` which won't be instance decls
          -- unless there are standalone instances
        [] -> putStrLn "  'Color' decl not found"
    Nothing -> putStrLn "  Foo.Types not found"

  -- Test 4: Module rename
  putStrLn "\n=== Test 4: Module Rename ==="
  case renameModule proj "Foo.Utils" "Foo.Helpers" of
    RefactorSuccess plan -> do
      putStrLn $ "  Description: " ++ T.unpack (epDescription plan)
      putStrLn $ "  Files edited: " ++ show (Map.keys (epEdits plan))
      putStrLn $ "  File renames: " ++ show (Map.toList (epFileRenames plan))
      -- Verify it touches all relevant files
      let editCount = sum (map length (Map.elems (epEdits plan)))
      putStrLn $ "  Total edits: " ++ show editCount
      if Map.null (epFileRenames plan)
        then putStrLn "  FAIL: No file renames generated"
        else putStrLn "  OK: File renames present"
    RefactorError err ->
      putStrLn $ "  ERROR: " ++ T.unpack err

  -- Test: rename to already-existing name
  case renameModule proj "Foo.Utils" "Foo.Types" of
    RefactorError err -> putStrLn $ "  OK: Rejects duplicate: " ++ T.unpack err
    RefactorSuccess _ -> putStrLn "  FAIL: Should reject rename to existing module"

  -- Test 5: Split module
  putStrLn "\n=== Test 5: Split Module ==="
  case splitModule proj "Foo.Utils" "Foo.Math" ["double"] of
    RefactorSuccess plan -> do
      putStrLn $ "  Description: " ++ T.unpack (epDescription plan)
      putStrLn $ "  Files edited: " ++ show (Map.keys (epEdits plan))
      let editCount = sum (map length (Map.elems (epEdits plan)))
      putStrLn $ "  Total edits: " ++ show editCount
      -- Check the new module file is being created
      let newModPath = "/tmp/test-project/src/Foo/Math.hs"
      if Map.member newModPath (epEdits plan)
        then putStrLn "  OK: New module file created"
        else putStrLn $ "  WARN: Expected new module at " ++ newModPath
    RefactorError err ->
      putStrLn $ "  ERROR: " ++ T.unpack err

  -- Test: split with empty selection
  case splitModule proj "Foo.Utils" "Foo.Math" [] of
    RefactorError err -> putStrLn $ "  OK: Rejects empty split: " ++ T.unpack err
    RefactorSuccess _ -> putStrLn "  FAIL: Should reject empty split"

  -- Test 6: Declaration reordering
  putStrLn "\n=== Test 6: Declaration Reordering ==="
  case Map.lookup "Foo.Utils" mods of
    Just utilsMi -> do
      putStrLn $ "  Decl order: " ++ show (map diName (miDecls utilsMi))
      -- Try moving index 0 (describe) down
      case reorderDeclaration utilsMi 0 MoveDown of
        RefactorSuccess plan -> do
          putStrLn $ "  OK: Reorder describe down: " ++ T.unpack (epDescription plan)
          let editCount = sum (map length (Map.elems (epEdits plan)))
          putStrLn $ "  Total edits: " ++ show editCount
        RefactorError err ->
          putStrLn $ "  ERROR: " ++ T.unpack err
      -- Try moving index 0 up (should fail - at top)
      case reorderDeclaration utilsMi 0 MoveUp of
        RefactorError err -> putStrLn $ "  OK: Cannot move up from top: " ++ T.unpack err
        RefactorSuccess _ -> putStrLn "  FAIL: Should not allow moving up from index 0"
    Nothing -> putStrLn "  Foo.Utils not found"

  -- Test 7: Formatter detection
  putStrLn "\n=== Test 7: Formatter Support ==="
  formatter <- detectFormatter "/tmp/test-project"
  putStrLn $ "  Detected formatter: " ++ show formatter
  let cfg = defaultFormatterConfig
  putStrLn $ "  Default config: " ++ show cfg

  -- Test: ModuleInfo has miModuleDeclRange
  putStrLn "\n=== Test Extra: miModuleDeclRange ==="
  case Map.lookup "Foo.Types" mods of
    Just typesMi -> do
      putStrLn $ "  Foo.Types module decl range: " ++ show (miModuleDeclRange typesMi)
      case miModuleDeclRange typesMi of
        Just _ -> putStrLn "  OK: Module decl range present"
        Nothing -> putStrLn "  WARN: Module decl range is Nothing"
    Nothing -> putStrLn "  Foo.Types not found"

  -- Test: findUnusedImports with qualified awareness
  putStrLn "\n=== Test Extra: Unused Import Detection ==="
  case Map.lookup "Foo.Utils" mods of
    Just utilsMi -> do
      let unused = findUnusedImports utilsMi
      putStrLn $ "  Unused imports in Foo.Utils: " ++ show (map iiModuleName unused)
    Nothing -> putStrLn "  Foo.Utils not found"

  putStrLn "\n=== All tests complete ==="
