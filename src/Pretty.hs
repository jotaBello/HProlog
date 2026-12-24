{-|
Module      : Pretty
Description : Prolog syntax pretty-printer
License     : MIT

Formats 'Term', t'Clause', 'Program', 'Goal', 'Subst', and 'SLDTree' values
back into readable Prolog syntax, including list sugar and atom quoting.
-}
module Pretty
  ( prettyTerm
  , prettyClause
  , prettyProgram
  , prettyGoal
  , prettySubst
  , prettyAnswers
  , prettyTree
  ) where

import Data.Char (isAlphaNum, isDigit, isLower)
import Data.List (intercalate)
import Syntax (Term(..), Clause(..), Program, Goal, Subst)
import Search (SLDTree(..))

-- ============================================================================
-- 1. Terms and Prolog Lists
-- ============================================================================

-- | Convert a 'Term' into readable Prolog syntax, reconstructing lists
-- such as @[a, b]@ and @[H | T]@ and quoting atoms as needed to round-trip.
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

-- | Format a definite clause as a fact or rule terminated by @.@.
prettyClause :: Clause -> String
prettyClause (Clause h [])   = prettyTerm h ++ "."
prettyClause (Clause h body) =
  prettyTerm h ++ " :- " ++ intercalate ", " (map prettyTerm body) ++ "."

-- | Format a program with one clause per line.
prettyProgram :: Program -> String
prettyProgram = unlines . map prettyClause

-- | Format a conjunction of goal terms (or @[]@ if empty).
prettyGoal :: Goal -> String
prettyGoal []    = "[]"
prettyGoal terms = intercalate ", " (map prettyTerm terms)

-- | Format a single computed answer substitution (or @true.@ if empty).
prettySubst :: Subst -> String
prettySubst []       = "true."
prettySubst bindings =
  intercalate ", " [ v ++ " = " ++ prettyTerm t | (v, t) <- bindings ] ++ "."

-- | Format the full list of answers returned by search (or @false.@ if empty).
prettyAnswers :: [Subst] -> String
prettyAnswers [] = "false."
prettyAnswers xs = unlines (map prettySubst xs)

-- ============================================================================
-- 3. SLD Derivation Trees
-- ============================================================================

-- | Render an 'SLDTree' up to @maxDepth@ using Unicode tree connectors,
-- compact status symbols, and per-step substitutions.
prettyTree :: Int -> SLDTree -> String
prettyTree maxDepth root = unlines (render True maxDepth "" [] root)
  where
    render :: Bool -> Int -> String -> Subst -> SLDTree -> [String]
    render _ _ _ stepSubst (Success subst) =
      ["✓ " ++ prettySubst subst ++ formatStep stepSubst]
    render isRoot _ _ stepSubst (Fail goal) =
      [goalPrefix isRoot ++ prettyGoal goal ++ "  ✗" ++ formatStep stepSubst]
    render isRoot depth _ stepSubst (Node goal _)
      | depth <= 0 =
          [goalPrefix isRoot ++ prettyGoal goal ++ "  …" ++ formatStep stepSubst]
    render isRoot depth prefix stepSubst (Node goal children) =
      (goalPrefix isRoot ++ prettyGoal goal ++ formatStep stepSubst)
      : renderChildren (depth - 1) prefix children

    goalPrefix :: Bool -> String
    goalPrefix True  = "?- "
    goalPrefix False = ""

    renderChildren :: Int -> String -> [(Subst, SLDTree)] -> [String]
    renderChildren _ _ [] = []
    renderChildren depth prefix [(stepSubst, lastChild)] =
      addConnector (prefix ++ "└── ") (render False depth (prefix ++ "    ") stepSubst lastChild)
    renderChildren depth prefix ((stepSubst, child) : rest) =
      addConnector (prefix ++ "├── ") (render False depth (prefix ++ "│   ") stepSubst child)
      ++ renderChildren depth prefix rest

    addConnector :: String -> [String] -> [String]
    addConnector _ [] = []
    addConnector connector (firstLine : restLines) =
      (connector ++ firstLine) : restLines

    formatStep :: Subst -> String
    formatStep []       = ""
    formatStep bindings =
      "  {" ++ intercalate ", " [ v ++ " = " ++ prettyTerm t | (v, t) <- bindings ] ++ "}"
