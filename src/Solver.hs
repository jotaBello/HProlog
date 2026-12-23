{-|
Module      : Solver
Description : Variable renaming, SLD resolution steps, and answer extraction
License     : MIT

Provides collision-free step-indexed variable renaming, leftmost-literal SLD
resolution steps, and cleanup of computed answer substitutions.
-}
module Solver
  ( renameTerm
  , renameClause
  , nextFreeStep
  , resolveWithClause
  , resolveStep
  , restrictSubst
  , extractAnswer
  , extractAnswerFor
  ) where

import Data.Char (isDigit)
import Data.List (nub)
import Data.Maybe (mapMaybe)
import Text.Read (readMaybe)
import Syntax (Term(..), Clause(..), Var, Program, Goal, Subst, isAnonVar, varsInGoal, varsInTerm)
import Unify (applySubst, applySubstGoal, unify)

-- ============================================================================
-- 1. Variable Renaming
-- ============================================================================

-- | Append a step suffix to every variable in a term (e.g. @X@ becomes @X_1@).
renameTerm :: Int -> Term -> Term
renameTerm step (Var v)            = Var (v ++ "_" ++ show step)
renameTerm step (Struct name args) = Struct name (map (renameTerm step) args)

-- | Rename all variables occurring in both the head and body of a clause.
renameClause :: Int -> Clause -> Clause
renameClause step (Clause h body) =
  Clause (renameTerm step h) (map (renameTerm step) body)

-- | Return the smallest step index (@>= 1@) strictly greater than any numeric
-- @_n@ suffix appearing in the given variable names, preventing capture.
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

-- | Attempt one SLD resolution step between the leftmost atom of a goal
-- and a single clause from the program (renamed using a collision-free step).
-- Returns @'Just' (newResolvent, mgu)@ on success, or 'Nothing' on failure.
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

-- | Expand a goal against every clause in the program (preserving clause order),
-- returning all valid @(resolvent, mgu)@ pairs for this step.
resolveStep :: Program -> Int -> Goal -> [(Goal, Subst)]
resolveStep prog step goal = mapMaybe (resolveWithClause step goal) prog

-- ============================================================================
-- 3. Computed Answer Extraction
-- ============================================================================

-- | Keep only bindings for variables in the given list, discarding trivial @X = X@ bindings.
restrictSubst :: [Var] -> Subst -> Subst
restrictSubst vars subst =
  [ (v, t) | (v, t) <- subst, v `elem` vars, t /= Var v ]

-- | Restrict the accumulated substitution of an SLD refutation to the visible
-- (non-anonymous) variables occurring in the initial goal, eliminating internal
-- renamed variable aliases and formatting any remaining anonymous vars cleanly.
extractAnswer :: Goal -> Subst -> Subst
extractAnswer initialGoal = extractAnswerFor (varsInGoal initialGoal)

-- | Clean up an answer substitution over an explicit list of query or equation variables.
extractAnswerFor :: [Var] -> Subst -> Subst
extractAnswerFor allVars subst =
  let visibleVars = filter (not . isAnonVar) allVars
      restricted  = restrictSubst visibleVars subst
      aliased     = eliminateInternalAliases visibleVars restricted
  in beautifyAnonVars allVars aliased

-- Replaces any leftover internal anonymous markers ('_#1', ...) inside answer
-- terms with readable names ('_1', '_2', ...) that do not collide with 'allVars'
-- or any other variables appearing in the substitution.
beautifyAnonVars :: [Var] -> Subst -> Subst
beautifyAnonVars allVars subst =
  let existing = nub (allVars ++ concatMap (varsInTerm . snd) subst)
      anonVars = nub (filter isAnonVar (concatMap (varsInTerm . snd) subst))
      (_, _, mapping) = foldl pickName (existing, 1 :: Int, []) anonVars
      aliasSub = [ (a, Var r) | (a, r) <- mapping ]
  in [ (v, applySubst aliasSub t) | (v, t) <- subst ]
  where
    pickName (used, n, acc) anon =
      let (n', name) = nextFresh used n
      in (name : used, n', (anon, name) : acc)

    nextFresh used n =
      let candidate = "_" ++ show n
      in if candidate `elem` used
           then nextFresh used (n + 1)
           else (n + 1, candidate)

-- Rewrites internal variables u (not in goalVars) directly aliased by one or
-- more goal variables (v = u) to a representative goal variable, then drops
-- trivial bindings v = v.
eliminateInternalAliases :: [Var] -> Subst -> Subst
eliminateInternalAliases goalVars subst =
  [ (v, t')
  | (v, t) <- subst
  , let t' = applySubst aliasSubst t
  , t' /= Var v
  ]
  where
    goalAliases :: [(Var, Var)]
    goalAliases =
      [ (u, v)
      | v <- goalVars
      , Just (Var u) <- [lookup v subst]
      , u `notElem` goalVars
      ]

    -- Picks the last goal variable (in goalVars order) bound to each internal var,
    -- so e.g. [(X, A_1), (Y, A_1)] simplifies to X = Y.
    aliasSubst :: Subst
    aliasSubst =
      foldr
        (\(u, v) acc ->
           case lookup u acc of
             Nothing -> (u, Var v) : acc
             Just _  -> acc)
        []
        goalAliases