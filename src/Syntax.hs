{-|
Module      : Syntax
Description : Core abstract syntax tree and helpers for pure Prolog
License     : MIT

Core data types representing terms, definite (Horn) clauses, programs, goals,
and substitutions, together with smart constructors and inspection helpers.
-}
module Syntax
  ( Name
  , Var
  , Term(..)
  , Clause(..)
  , Program
  , Goal
  , Subst
  , var
  , atom
  , struct
  , fact
  , rule
  , nil
  , cons
  , fromList
  , fromListWithTail
  , varsInTerm
  , varsInGoal
  , varsInClause
  , isFact
  , isGround
  , isAnonVar
  ) where

import Data.Char (isDigit)
import Data.List (nub)

-- ============================================================================
-- 1. Core Algebraic Data Types
-- ============================================================================

-- | Atom or functor identifier name.
type Name = String

-- | Logic variable name.
type Var  = String

-- | A Prolog term: either a variable (e.g. @X@) or a compound term @f(t1, ..., tn)@.
-- Atoms and numbers are represented as 0-arity 'Struct' values.
data Term
  = Var Var           -- ^ Logic variable.
  | Struct Name [Term] -- ^ Atom (empty argument list) or compound term.
  deriving (Eq, Show)

-- | A definite (Horn) clause of the form @Head :- Body1, Body2, ...@.
data Clause = Clause
  { clauseHead :: Term   -- ^ Head literal of the clause.
  , clauseBody :: [Term] -- ^ Body literals (empty for facts).
  } deriving (Eq, Show)

-- | A Prolog program (ordered list of definite clauses).
type Program = [Clause]

-- | A query or resolvent (conjunction of goal literals).
type Goal    = [Term]

-- | A variable substitution mapping variable names to terms.
type Subst   = [(Var, Term)]

-- ============================================================================
-- 2. Helper Constructors
-- ============================================================================

-- | Construct a variable term.
var :: Var -> Term
var = Var

-- | Construct an atom (0-arity 'Struct').
atom :: Name -> Term
atom name = Struct name []

-- | Construct a compound term.
struct :: Name -> [Term] -> Term
struct = Struct

-- | Construct a fact (a clause with an empty body).
fact :: Term -> Clause
fact h = Clause h []

-- | Construct a rule from a head term and a body goal list.
rule :: Term -> [Term] -> Clause
rule = Clause

-- | The empty Prolog list (@[]@).
nil :: Term
nil = atom "[]"

-- | Construct a Prolog list cell (@./2@).
cons :: Term -> Term -> Term
cons h t = Struct "." [h, t]

-- | Convert a Haskell list of terms into a proper Prolog list: @[a, b]@ becomes @.(a, .(b, []))@.
fromList :: [Term] -> Term
fromList = foldr cons nil

-- | Build a Prolog list with an explicit tail: @[X, Y | Rest]@.
fromListWithTail :: [Term] -> Term -> Term
fromListWithTail elems tailTerm = foldr cons tailTerm elems

-- ============================================================================
-- 3. Pure Inspection Functions
-- ============================================================================

-- | Return all distinct variables occurring in a term, preserving first-seen order.
varsInTerm :: Term -> [Var]
varsInTerm = nub . go
  where
    go (Var v)       = [v]
    go (Struct _ ts) = concatMap go ts

-- | Return all distinct variables occurring in a goal.
varsInGoal :: Goal -> [Var]
varsInGoal = nub . concatMap varsInTerm

-- | Return all distinct variables occurring in a clause head or body.
varsInClause :: Clause -> [Var]
varsInClause c = nub (varsInTerm (clauseHead c) ++ varsInGoal (clauseBody c))

-- | Return 'True' if a clause has an empty body.
isFact :: Clause -> Bool
isFact = null . clauseBody

-- | Return 'True' if a term contains no variables.
isGround :: Term -> Bool
isGround = null . varsInTerm

-- | Identify anonymous wildcard variables freshened by the parser (e.g. @_#1@).
-- The @#@ character cannot appear in identifiers parsed from Prolog source.
isAnonVar :: Var -> Bool
isAnonVar ('_' : '#' : ds) = not (null ds) && all isDigit ds
isAnonVar _                = False