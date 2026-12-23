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

type Name = String
type Var  = String

-- A Prolog term is either a variable (e.g. X) or a compound term f(t1, ..., tn).
data Term
  = Var Var
  | Struct Name [Term]
  deriving (Eq, Show)

-- A definite clause (Horn clause): Head :- Body1, Body2, ...
data Clause = Clause
  { clauseHead :: Term
  , clauseBody :: [Term]
  } deriving (Eq, Show)

type Program = [Clause]
type Goal    = [Term]
type Subst   = [(Var, Term)]

-- ============================================================================
-- 2. Helper Constructors
-- ============================================================================

var :: Var -> Term
var = Var

atom :: Name -> Term
atom name = Struct name []

struct :: Name -> [Term] -> Term
struct = Struct

fact :: Term -> Clause
fact h = Clause h []

rule :: Term -> [Term] -> Clause
rule = Clause

nil :: Term
nil = atom "[]"

cons :: Term -> Term -> Term
cons h t = Struct "." [h, t]

-- Converts a Haskell list of terms into a proper Prolog list: [a, b] -> .(a, .(b, []))
fromList :: [Term] -> Term
fromList = foldr cons nil

-- Builds a Prolog list with an explicit tail: [X, Y | Rest]
fromListWithTail :: [Term] -> Term -> Term
fromListWithTail elems tailTerm = foldr cons tailTerm elems

-- ============================================================================
-- 3. Pure Inspection Functions
-- ============================================================================

-- Returns all distinct variables occurring in a term (preserving first-seen order).
varsInTerm :: Term -> [Var]
varsInTerm = nub . go
  where
    go (Var v)       = [v]
    go (Struct _ ts) = concatMap go ts

varsInGoal :: Goal -> [Var]
varsInGoal = nub . concatMap varsInTerm

varsInClause :: Clause -> [Var]
varsInClause c = nub (varsInTerm (clauseHead c) ++ varsInGoal (clauseBody c))

isFact :: Clause -> Bool
isFact = null . clauseBody

isGround :: Term -> Bool
isGround = null . varsInTerm

-- Identifies anonymous wildcard variables freshened by the parser ('_#1', ...).
-- The '#' cannot appear in identifiers parsed from Prolog source.
isAnonVar :: Var -> Bool
isAnonVar ('_' : '#' : ds) = not (null ds) && all isDigit ds
isAnonVar _                = False