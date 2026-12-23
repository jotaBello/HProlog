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

-- Represents the entire search space of SLD derivations for a goal.
-- Thanks to Haskell's lazy evaluation, infinite branches are only expanded
-- on demand when a traversal strategy visits them.
data SLDTree
  = Success Subst          
  | Fail Goal             
  | Node Goal [SLDTree]
  deriving (Eq, Show)

-- Builds the SLD derivation tree for a program and goal.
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

data Strategy = DFS | BFS
  deriving (Eq, Show)

-- Depth-First Search with chronological backtracking.
dfs :: SLDTree -> [Subst]
dfs (Success subst)   = [subst]
dfs (Fail _)          = []
dfs (Node _ children) = concatMap dfs children

-- Breadth-First Search using a two-list FIFO queue (amortized O(1) operations).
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

solveWith :: Strategy -> Program -> Goal -> [Subst]
solveWith DFS prog goal = dfs (buildTree prog goal)
solveWith BFS prog goal = bfs (buildTree prog goal)

solveDFS :: Program -> Goal -> [Subst]
solveDFS = solveWith DFS

solveBFS :: Program -> Goal -> [Subst]
solveBFS = solveWith BFS