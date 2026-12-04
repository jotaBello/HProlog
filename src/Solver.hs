module Solver
  ( renameTerm
  , renameClause
  , resolveWithClause
  , resolveStep
  , restrictSubst
  , extractAnswer
  ) where

import Data.Maybe (mapMaybe)
import Syntax (Term(..), Clause(..), Var, Program, Goal, Subst, varsInGoal)
import Unify (applySubstGoal, unify)

-- ============================================================================
-- 1. Variable Renaming
-- ============================================================================

-- Appends a step suffix to every variable in a term (e.g. X -> X_1)
renameTerm :: Int -> Term -> Term
renameTerm step (Var v)            = Var (v ++ "_" ++ show step)
renameTerm step (Struct name args) = Struct name (map (renameTerm step) args)

-- Renames all variables occurring in both the head and body of a clause.
renameClause :: Int -> Clause -> Clause
renameClause step (Clause h body) =
  Clause (renameTerm step h) (map (renameTerm step) body)

-- ============================================================================
-- 2. SLD Resolution Step (Leftmost Selection Rule)
-- ============================================================================

-- Attempts one SLD resolution step between the leftmost atom of a goal
-- and a single clause from the program (renamed using 'step').
-- Returns Just (newResolvent, mgu) on success, or Nothing on failure.
resolveWithClause :: Int -> Goal -> Clause -> Maybe (Goal, Subst)
resolveWithClause _ [] _ = Nothing
resolveWithClause step (selected : restGoal) clause =
  let Clause headTerm bodyTerms = renameClause step clause
  in case unify selected headTerm of
       Nothing  -> Nothing
       Just mgu ->
         let resolvent = applySubstGoal mgu (bodyTerms ++ restGoal)
         in Just (resolvent, mgu)

-- Expands a goal against every clause in the program (preserving clause order),
-- returning all valid (resolvent, mgu) pairs for this step.
resolveStep :: Program -> Int -> Goal -> [(Goal, Subst)]
resolveStep prog step goal = mapMaybe (resolveWithClause step goal) prog

-- ============================================================================
-- 3. Computed Answer Extraction (src)
-- ============================================================================

-- Keeps only bindings for variables in the given list (discarding trivial X = X).
restrictSubst :: [Var] -> Subst -> Subst
restrictSubst vars subst =
  [ (v, t) | (v, t) <- subst, v `elem` vars, t /= Var v ]

-- Restricts the accumulated substitution of an SLD refutation
-- to the variables occurring in the initial goal.
extractAnswer :: Goal -> Subst -> Subst
extractAnswer initialGoal = restrictSubst (varsInGoal initialGoal)