module Syntax
  ( Name
  , Var
  , Term(..)
  , Clause(..)
  , Program
  , Goal
  , Subst
  ) where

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