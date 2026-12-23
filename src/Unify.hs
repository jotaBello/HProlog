{-|
Module      : Unify
Description : Substitutions, occurs check, and equation-based MGU unification
License     : MIT

Implements substitution application and composition alongside first-order
unification with an occurs check that rejects cyclic bindings such as @X = f(X)@.
-}
module Unify
  ( emptySubst
  , applySubst
  , applySubstGoal
  , composeSubst
  , occursIn
  , unify
  , unifyAll
  ) where

import Syntax (Term(..), Var, Goal, Subst)

-- ============================================================================
-- 1. Substitutions
-- ============================================================================

-- | The identity (empty) substitution.
emptySubst :: Subst
emptySubst = []

-- | Apply a substitution to a single term.
applySubst :: Subst -> Term -> Term
applySubst subst (Var v) =
  case lookup v subst of
    Just term -> term
    Nothing   -> Var v
applySubst subst (Struct name args) =
  Struct name (map (applySubst subst) args)

-- | Apply a substitution to every term in a goal.
applySubstGoal :: Subst -> Goal -> Goal
applySubstGoal subst = map (applySubst subst)

-- | Compose two substitutions (@s2 . s1@): applies @s1@ first, then @s2@.
composeSubst :: Subst -> Subst -> Subst
composeSubst s2 s1 = updatedS1 ++ newFromS2
  where
    updatedS1 = [ (v, applySubst s2 t) | (v, t) <- s1 ]
    newFromS2 = [ (v, t) | (v, t) <- s2, lookup v s1 == Nothing ]

-- ============================================================================
-- 2. Occurs Check & Unification (MGU)
-- ============================================================================

-- | Return 'True' if the given variable occurs anywhere inside a term.
occursIn :: Var -> Term -> Bool
occursIn v (Var x)         = v == x
occursIn v (Struct _ args) = any (occursIn v) args

-- | Unify two terms and return their Most General Unifier (MGU), if one exists.
unify :: Term -> Term -> Maybe Subst
unify t1 t2 = unifyAll [(t1, t2)]

-- | Solve a system of term equations @[(t1, u1), (t2, u2), ...]@ step by step,
-- returning their Most General Unifier (MGU) or 'Nothing' on clash or occurs-check failure.
unifyAll :: [(Term, Term)] -> Maybe Subst
unifyAll eqs = solve eqs emptySubst
  where
    solve :: [(Term, Term)] -> Subst -> Maybe Subst
    solve [] subst = Just subst
    solve ((t1, t2) : rest) subst =
      case (applySubst subst t1, applySubst subst t2) of
        -- 1. Identical variables: X = X
        (Var x, Var y) | x == y ->
          solve rest subst

        -- 2. Variable on the left: X = t
        (Var x, t) ->
          bindVar x t rest subst

        -- 3. Variable on the right: t = X
        (t, Var x) ->
          bindVar x t rest subst

        -- 4. Two compound terms: f(a1..an) = g(b1..bm)
        (Struct f args1, Struct g args2)
          | f == g && length args1 == length args2 ->
              solve (zip args1 args2 ++ rest) subst
          | otherwise ->
              Nothing

    bindVar :: Var -> Term -> [(Term, Term)] -> Subst -> Maybe Subst
    bindVar x t rest subst
      | occursIn x t = Nothing  -- Occurs check failure!
      | otherwise    =
          let subst' = composeSubst [(x, t)] subst
          in solve rest subst'