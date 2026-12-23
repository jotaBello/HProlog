module Pretty
  ( prettyTerm
  , prettyClause
  , prettyProgram
  , prettyGoal
  , prettySubst
  , prettyAnswers
  ) where

import Data.Char (isAlphaNum, isDigit, isLower)
import Data.List (intercalate)
import Syntax (Term(..), Clause(..), Program, Goal, Subst)

-- ============================================================================
-- 1. Terms and Prolog Lists
-- ============================================================================

-- Converts a Term into readable Prolog syntax, reconstructing lists [a, b] and [H | T].
prettyTerm :: Term -> String
prettyTerm (Var v)              = v
prettyTerm (Struct "[]" [])     = "[]"
prettyTerm t@(Struct "." [_,_]) = prettyList t
prettyTerm (Struct name [])
  | isNumberAtom name           = name
  | otherwise                   = prettyAtom name
prettyTerm (Struct name args)   =
  prettyAtom name ++ "(" ++ intercalate ", " (map prettyTerm args) ++ ")"

-- Formats a Prolog atom, single-quoting it (with '' escapes) if needed to round-trip.
prettyAtom :: String -> String
prettyAtom name
  | isPlainAtom name = name
  | otherwise        = "'" ++ concatMap escapeQuote name ++ "'"
  where
    escapeQuote '\'' = "''"
    escapeQuote c    = [c]

isPlainAtom :: String -> Bool
isPlainAtom (c : cs) = isLower c && all (\ch -> isAlphaNum ch || ch == '_') cs
isPlainAtom []       = False

isNumberAtom :: String -> Bool
isNumberAtom s = not (null s) && all isDigit s

-- Formats a Prolog list built with the "./2" functor.
prettyList :: Term -> String
prettyList term =
  case splitList term of
    (elems, Nothing) ->
      "[" ++ intercalate ", " (map prettyTerm elems) ++ "]"
    (elems, Just tailTerm) ->
      "[" ++ intercalate ", " (map prettyTerm elems) ++ " | " ++ prettyTerm tailTerm ++ "]"

-- Peels off consecutive "./2" constructors into (elements, optional improper tail).
splitList :: Term -> ([Term], Maybe Term)
splitList (Struct "[]" [])    = ([], Nothing)
splitList (Struct "." [h, t]) =
  let (elems, mTail) = splitList t
  in (h : elems, mTail)
splitList other               = ([], Just other)

-- ============================================================================
-- 2. Clauses, Programs, Goals, and Substitutions
-- ============================================================================

prettyClause :: Clause -> String
prettyClause (Clause h [])   = prettyTerm h ++ "."
prettyClause (Clause h body) =
  prettyTerm h ++ " :- " ++ intercalate ", " (map prettyTerm body) ++ "."

prettyProgram :: Program -> String
prettyProgram = unlines . map prettyClause

prettyGoal :: Goal -> String
prettyGoal []    = "[]"
prettyGoal terms = intercalate ", " (map prettyTerm terms)

-- Formats a single computed answer substitution (src).
prettySubst :: Subst -> String
prettySubst []       = "true."
prettySubst bindings =
  intercalate ", " [ v ++ " = " ++ prettyTerm t | (v, t) <- bindings ] ++ "."

-- Formats the full list of answers returned by solveDFS / solveBFS.
prettyAnswers :: [Subst] -> String
prettyAnswers [] = "false."
prettyAnswers xs = unlines (map prettySubst xs)