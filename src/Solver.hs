module Solver
  ( renameTerm
  , renameClause
  , nextFreeStep
  , resolveWithClause
  , resolveStep
  , restrictSubst
  , extractAnswer
  ) where

import Data.Char (isDigit)
import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)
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

-- Returns the smallest step index (>= 1) strictly greater than any numeric
-- '_n' suffix appearing in the given variable names, preventing capture.
nextFreeStep :: [Var] -> Int
nextFreeStep vars = 1 + maximum (0 : mapMaybe trailingStep vars)
  where
    trailingStep :: Var -> Maybe Int
    trailingStep v =
      case break (== '_') (reverse v) of
        (revDigits@(_ : _), '_' : _)
          | all isDigit revDigits ->
              case readMaybe (reverse revDigits) :: Maybe Integer of
                Just n | n >= 0 && n < toInteger (maxBound :: Int) ->
                  Just (fromInteger n)
                _ -> Nothing
        _ -> Nothing

-- ============================================================================
-- 2. SLD Resolution Step (Leftmost Selection Rule)
-- ============================================================================

-- Attempts one SLD resolution step between the leftmost atom of a goal
-- and a single clause from the program (renamed using a collision-free step).
-- Returns Just (newResolvent, mgu) on success, or Nothing on failure.
resolveWithClause :: Int -> Goal -> Clause -> Maybe (Goal, Subst)
resolveWithClause _ [] _ = Nothing
resolveWithClause step goal@(selected : restGoal) clause =
  let effectiveStep = max step (nextFreeStep (varsInGoal goal))
      Clause headTerm bodyTerms = renameClause effectiveStep clause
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