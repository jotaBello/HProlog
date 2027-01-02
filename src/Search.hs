{-|
Module      : Search
Description : Lazy SLD derivation trees and DFS/BFS search strategies
License     : MIT

Constructs potentially infinite SLD derivation trees lazily and traverses them
using either depth-first search ('DFS') or breadth-first search ('BFS').
-}
module Search
  ( SLDTree(..)
  , Strategy(..)
  , SearchResult(..)
  , defaultStepLimit
  , buildTree
  , dfs
  , bfs
  , dfsLimit
  , bfsLimit
  , solveWith
  , solveWithLimit
  , solveDFS
  , solveBFS
  ) where

import Syntax (Program, Goal, Subst, varsInGoal, varsInTerm)
import Unify (emptySubst, composeSubst)
import Solver (resolveStep, extractAnswer, nextFreeStep, restrictSubst)

-- ============================================================================
-- 1. Lazy SLD Derivation Tree
-- ============================================================================

-- | Represents the search space of SLD derivations for a goal.
-- Thanks to Haskell's lazy evaluation, infinite branches are only expanded
-- on demand when a traversal strategy visits them.
data SLDTree
  = Success Subst                -- ^ Refutation leaf carrying the extracted answer substitution.
  | Fail Goal                    -- ^ Dead-end goal with no matching clauses.
  | Node Goal [(Subst, SLDTree)] -- ^ Internal goal node and its ordered @(stepSubst, child)@ derivations.
  deriving (Eq, Show)

-- | Build the lazy SLD derivation tree for a program and initial goal.
-- Each child edge retains the resolution substitution restricted to the
-- variables of the selected leftmost literal.
buildTree :: Program -> Goal -> SLDTree
buildTree prog initialGoal =
  go (nextFreeStep (varsInGoal initialGoal)) initialGoal emptySubst
  where
    go :: Int -> Goal -> Subst -> SLDTree
    go _ [] accSubst =
      Success (extractAnswer initialGoal accSubst)
    go step goal@(selected : _) accSubst =
      case resolveStep prog step goal of
        []       -> Fail goal
        children ->
          let selVars = varsInTerm selected
          in Node goal
               [ (restrictSubst selVars mgu, go (step + 1) resolvent (composeSubst mgu accSubst))
               | (resolvent, mgu) <- children
               ]

-- ============================================================================
-- 2. Traversal Strategies (DFS vs. BFS)
-- ============================================================================

-- | Traversal strategy used to enumerate answers from an 'SLDTree'.
data Strategy
  = DFS -- ^ Depth-first search with chronological backtracking.
  | BFS -- ^ Breadth-first search (complete over infinite trees).
  deriving (Eq, Show)

-- | Result element produced by bounded lazy search strategies.
data SearchResult
  = Answer Subst     -- ^ Computed answer substitution.
  | LimitReached Int -- ^ Expansion budget reached before finding the next answer.
  deriving (Eq, Show)

-- | Default per-answer node-expansion limit shared by CLI and WASM.
-- Chosen from local benchmarks on @cruzar_rio.pl@ so realistic BFS queries
-- succeed easily while non-terminating loops stop after a few seconds.
defaultStepLimit :: Int
defaultStepLimit = 100000

-- | Traverse an 'SLDTree' using depth-first search with chronological backtracking.
dfs :: SLDTree -> [Subst]
dfs (Success subst)   = [subst]
dfs (Fail _)          = []
dfs (Node _ children) = concatMap (dfs . snd) children

-- | Traverse an 'SLDTree' using lazy DFS with a per-answer node-expansion limit.
-- The counter resets to @limit@ after each yielded 'Answer'.
dfsLimit :: Int -> SLDTree -> [SearchResult]
dfsLimit limit root = go limit [root]
  where
    go :: Int -> [SLDTree] -> [SearchResult]
    go _ [] = []
    go remaining _
      | remaining <= 0 = [LimitReached limit]
    go _ (Success subst : stack) =
      Answer subst : go limit stack
    go remaining (Fail _ : stack) =
      go (remaining - 1) stack
    go remaining (Node _ children : stack) =
      go (remaining - 1) (map snd children ++ stack)

-- | Traverse an 'SLDTree' using breadth-first search with a two-list FIFO queue
-- (amortized @O(1)@ queue operations).
bfs :: SLDTree -> [Subst]
bfs root = go [root] []
  where
    go :: [SLDTree] -> [SLDTree] -> [Subst]
    go [] [] = []
    go [] back = go (reverse back) []
    go (Success subst   : front) back = subst : go front back
    go (Fail _          : front) back = go front back
    go (Node _ children : front) back = go front (reverse (map snd children) ++ back)

-- | Traverse an 'SLDTree' using lazy BFS with a per-answer node-expansion limit.
-- The counter resets to @limit@ after each yielded 'Answer'.
bfsLimit :: Int -> SLDTree -> [SearchResult]
bfsLimit limit root = go limit [root] []
  where
    go :: Int -> [SLDTree] -> [SLDTree] -> [SearchResult]
    go _ [] [] = []
    go remaining [] back = go remaining (reverse back) []
    go remaining _ _
      | remaining <= 0 = [LimitReached limit]
    go _ (Success subst : front) back =
      Answer subst : go limit front back
    go remaining (Fail _ : front) back =
      go (remaining - 1) front back
    go remaining (Node _ children : front) back =
      go (remaining - 1) front (reverse (map snd children) ++ back)

-- ============================================================================
-- 3. High-Level Query Runners
-- ============================================================================

-- | Solve a goal against a program using the chosen search 'Strategy'.
solveWith :: Strategy -> Program -> Goal -> [Subst]
solveWith DFS prog goal = dfs (buildTree prog goal)
solveWith BFS prog goal = bfs (buildTree prog goal)

-- | Solve a goal lazily with a per-answer expansion budget.
solveWithLimit :: Strategy -> Int -> Program -> Goal -> [SearchResult]
solveWithLimit DFS limit prog goal = dfsLimit limit (buildTree prog goal)
solveWithLimit BFS limit prog goal = bfsLimit limit (buildTree prog goal)

-- | Solve a goal against a program using depth-first search.
solveDFS :: Program -> Goal -> [Subst]
solveDFS = solveWith DFS

-- | Solve a goal against a program using breadth-first search.
solveBFS :: Program -> Goal -> [Subst]
solveBFS = solveWith BFS