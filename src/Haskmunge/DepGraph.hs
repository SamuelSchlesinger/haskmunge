module Haskmunge.DepGraph
  ( ModuleDepGraph
  , buildDepGraph
  , checkMoveForCycles
  , CycleCheckResult(..)
  ) where

import Data.Text (Text)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Graph (stronglyConnComp, SCC(..))

import Haskmunge.Types

type ModuleDepGraph = Map.Map ModuleName (Set.Set ModuleName)

data CycleCheckResult
  = NoCycle
  | CycleFound [ModuleName]  -- the cycle path
  deriving (Show, Eq)

-- | Build a module dependency graph from the project.
-- For each module, collect the module names it imports, filtering to only
-- project-internal modules.
buildDepGraph :: Project -> ModuleDepGraph
buildDepGraph proj =
  let internalMods = Map.keysSet (projModules proj)
  in Map.map (\mi ->
       Set.fromList
         [ iiModuleName imp
         | imp <- miImports mi
         , iiModuleName imp `Set.member` internalMods
         ]
     ) (projModules proj)

-- | Simulate a move by adjusting graph edges based on dependency resolutions.
-- AddImport: target module gets edge to source module (needs import).
-- MoveTogether: no new edge needed (decl moves with it).
simulateMove :: ModuleDepGraph
             -> ModuleName  -- source module
             -> ModuleName  -- target module
             -> [(Text, DepResolution)]
             -> ModuleDepGraph
simulateMove graph srcMod tgtMod depResolutions =
  let -- For AddImport resolutions, the target needs to import from source
      addImportDeps = [ srcMod | (_, AddImport) <- depResolutions ]
      -- Add edges from target to source for AddImport deps
      addEdges g = foldl (\g' dep -> Map.adjust (Set.insert dep) tgtMod g') g addImportDeps
      -- If anything remains in source that target uses, target may also need import of source
      -- (the moved decl itself may reference things still in source)
  in addEdges graph

-- | Detect all cycles in a module dependency graph.
-- Returns all strongly connected components of size > 1.
detectCycles :: ModuleDepGraph -> [[ModuleName]]
detectCycles graph =
  let nodes = [ (modName, modName, Set.toList deps)
              | (modName, deps) <- Map.toList graph
              ]
      sccs = stronglyConnComp nodes
  in [ mods | CyclicSCC mods <- sccs ]

-- | Check if a move operation would introduce new cycles.
-- Builds the graph, simulates the move, detects cycles, and only reports
-- cycles that are new (not present before the move).
checkMoveForCycles :: Project
                   -> ModuleName  -- source module
                   -> ModuleName  -- target module
                   -> [(Text, DepResolution)]
                   -> CycleCheckResult
checkMoveForCycles proj srcMod tgtMod depResolutions =
  let graph = buildDepGraph proj
      oldCycles = Set.fromList (map Set.fromList (detectCycles graph))
      newGraph = simulateMove graph srcMod tgtMod depResolutions
      newCycles = detectCycles newGraph
      -- Only report cycles that didn't exist before
      freshCycles = [ c | c <- newCycles
                    , Set.fromList c `Set.notMember` oldCycles
                    ]
  in case freshCycles of
       []    -> NoCycle
       (c:_) -> CycleFound c
