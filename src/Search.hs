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
  , buildTree
  , dfs
  , bfs
  , solveWith
  , solveDFS
  , solveBFS
  ) where

import Syntax (Program, Goal, Subst, varsInGoal)
import Unify (emptySubst, composeSubst)
import Solver (resolveStep, extractAnswer, nextFreeStep)

-- ============================================================================
-- 1. Lazy SLD Derivation Tree
-- ============================================================================

-- | Represents the search space of SLD derivations for a goal.
-- Thanks to Haskell's lazy evaluation, infinite branches are only expanded
-- on demand when a traversal strategy visits them.
data SLDTree
  = Success Subst       -- ^ Refutation leaf carrying the extracted answer substitution.
  | Fail Goal           -- ^ Dead-end goal with no matching clauses.
  | Node Goal [SLDTree] -- ^ Internal goal node and its ordered child derivations.
  deriving (Eq, Show)

-- | Build the lazy SLD derivation tree for a program and initial goal.
buildTree :: Program -> Goal -> SLDTree
buildTree prog initialGoal =
  go (nextFreeStep (varsInGoal initialGoal)) initialGoal emptySubst
  where
    go :: Int -> Goal -> Subst -> SLDTree
    go _ [] accSubst =
      Success (extractAnswer initialGoal accSubst)
    go step goal accSubst =
      case resolveStep prog step goal of
        []       -> Fail goal
        children ->
          Node goal
            [ go (step + 1) resolvent (composeSubst mgu accSubst)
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

-- | Traverse an 'SLDTree' using depth-first search with chronological backtracking.
dfs :: SLDTree -> [Subst]
dfs (Success subst)   = [subst]
dfs (Fail _)          = []
dfs (Node _ children) = concatMap dfs children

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
    go (Node _ children : front) back = go front (reverse children ++ back)

-- ============================================================================
-- 3. High-Level Query Runners
-- ============================================================================

-- | Solve a goal against a program using the chosen search 'Strategy'.
solveWith :: Strategy -> Program -> Goal -> [Subst]
solveWith DFS prog goal = dfs (buildTree prog goal)
solveWith BFS prog goal = bfs (buildTree prog goal)

-- | Solve a goal against a program using depth-first search.
solveDFS :: Program -> Goal -> [Subst]
solveDFS = solveWith DFS

-- | Solve a goal against a program using breadth-first search.
solveBFS :: Program -> Goal -> [Subst]
solveBFS = solveWith BFS