module Bridge
  ( runQueryJson
  , runUnifyJson
  , runAstJson
  ) where

import Data.Char (ord, toLower)
import Data.List (intercalate)
import Numeric (showHex)

import Parser (parseEquationsStr, parseGoalStr, parseProgram, parseTermStr)
import Pretty (prettyGoal, prettySubst, prettyTerm)
import Search (SLDTree(..), Strategy(..), buildTree)
import Syntax (Subst, Term(..), Var)
import Unify (unifyAll)

-- ============================================================================
-- 1. Minimal Pure-Haskell JSON Helpers (zero extra dependencies)
-- ============================================================================

jsonStr :: String -> String
jsonStr s = "\"" ++ concatMap escapeChar s ++ "\""
  where
    escapeChar :: Char -> String
    escapeChar '"'  = "\\\""
    escapeChar '\\' = "\\\\"
    escapeChar '\b' = "\\b"
    escapeChar '\f' = "\\f"
    escapeChar '\n' = "\\n"
    escapeChar '\r' = "\\r"
    escapeChar '\t' = "\\t"
    escapeChar c
      | ord c < 0x20 =
          let hex = showHex (ord c) ""
          in "\\u" ++ replicate (4 - length hex) '0' ++ hex
      | otherwise = [c]

jsonBool :: Bool -> String
jsonBool True  = "true"
jsonBool False = "false"

jsonInt :: Int -> String
jsonInt = show

jsonArr :: [String] -> String
jsonArr xs = "[" ++ intercalate "," xs ++ "]"

jsonObj :: [(String, String)] -> String
jsonObj kvs =
  "{" ++ intercalate "," [ jsonStr k ++ ":" ++ v | (k, v) <- kvs ] ++ "}"

jsonError :: String -> String
jsonError msg = jsonObj
  [ ("ok", jsonBool False)
  , ("error", jsonStr msg)
  ]

jsonBinding :: (Var, Term) -> String
jsonBinding (v, t) = jsonObj
  [ ("var", jsonStr v)
  , ("value", jsonStr (prettyTerm t))
  ]

jsonSubst :: Subst -> String
jsonSubst s = jsonObj
  [ ("pretty", jsonStr (prettySubst s))
  , ("bindings", jsonArr (map jsonBinding s))
  ]

-- ============================================================================
-- 2. Bounded Search & SLD Tree Serialization
-- ============================================================================

maxStepBudget :: Int
maxStepBudget = 4000

clamp :: Int -> Int -> Int -> Int
clamp lo hi x
  | x < lo    = lo
  | x > hi    = hi
  | otherwise = x

parseStrategy :: String -> Strategy
parseStrategy s =
  case map toLower s of
    "bfs" -> BFS
    _     -> DFS

-- | Runs DFS or BFS with both an answer cap and a node-expansion budget
-- so infinite non-terminating branches cannot hang the browser worker.
-- Returns (answers, hasMoreOrTruncated, stepsUsed).
solveBounded :: Strategy -> Int -> Int -> SLDTree -> ([Subst], Bool, Int)
solveBounded DFS maxAns budget root =
  let (ans, _, remBudget, hitLimit) = goDfs maxAns budget root
  in (ans, hitLimit, budget - remBudget)
  where
    goDfs :: Int -> Int -> SLDTree -> ([Subst], Int, Int, Bool)
    goDfs 0 b _ = ([], 0, b, True)
    goDfs k 0 _ = ([], k, 0, True)
    goDfs k b (Success s) = ([s], k - 1, b - 1, False)
    goDfs k b (Fail _)    = ([], k, b - 1, False)
    goDfs k b (Node _ children) = goChildren k (b - 1) (map snd children)

    goChildren :: Int -> Int -> [SLDTree] -> ([Subst], Int, Int, Bool)
    goChildren k b [] = ([], k, b, False)
    goChildren 0 b _  = ([], 0, b, True)
    goChildren k 0 _  = ([], k, 0, True)
    goChildren k b (c : cs) =
      let (a1, k1, b1, hit1) = goDfs k b c
      in if k1 == 0 || b1 == 0
           then (a1, k1, b1, hit1 || not (null cs))
           else
             let (a2, k2, b2, hit2) = goChildren k1 b1 cs
             in (a1 ++ a2, k2, b2, hit1 || hit2)

solveBounded BFS maxAns budget root = goBfs maxAns budget [root]
  where
    goBfs :: Int -> Int -> [SLDTree] -> ([Subst], Bool, Int)
    goBfs _ b [] = ([], False, budget - b)
    goBfs 0 b _  = ([], True, budget - b)
    goBfs _ 0 _  = ([], True, budget)
    goBfs k b (Success s : queue) =
      let (rest, trunc, used) = goBfs (k - 1) (b - 1) queue
      in (s : rest, trunc, used)
    goBfs k b (Fail _ : queue) =
      goBfs k (b - 1) queue
    goBfs k b (Node _ children : queue) =
      goBfs k (b - 1) (queue ++ map snd children)

serializeTree :: Int -> SLDTree -> String
serializeTree _ (Success s) = jsonObj
  [ ("kind", jsonStr "success")
  , ("pretty", jsonStr (prettySubst s))
  , ("bindings", jsonArr (map jsonBinding s))
  ]
serializeTree _ (Fail g) = jsonObj
  [ ("kind", jsonStr "fail")
  , ("goal", jsonStr (prettyGoal g))
  ]
serializeTree 0 (Node g _) = jsonObj
  [ ("kind", jsonStr "truncated")
  , ("goal", jsonStr (prettyGoal g))
  ]
serializeTree depth (Node g children) = jsonObj
  [ ("kind", jsonStr "node")
  , ("goal", jsonStr (prettyGoal g))
  , ("children", jsonArr (map (serializeTree (depth - 1) . snd) children))
  ]

serializeTerm :: Term -> String
serializeTerm (Var v) = jsonObj
  [ ("kind", jsonStr "var")
  , ("name", jsonStr v)
  ]
serializeTerm (Struct name args) = jsonObj
  [ ("kind", jsonStr "struct")
  , ("name", jsonStr name)
  , ("args", jsonArr (map serializeTerm args))
  ]

-- ============================================================================
-- 3. Public JSON Entrypoints for the Web UI
-- ============================================================================

runQueryJson :: String -> String -> String -> Int -> Int -> String
runQueryJson progStr goalStr stratStr rawMaxAns rawMaxDepth =
  case parseProgram progStr of
    Left err -> jsonError ("Program parse error: " ++ err)
    Right prog ->
      case parseGoalStr goalStr of
        Left err -> jsonError ("Query parse error: " ++ err)
        Right goal ->
          let strat    = parseStrategy stratStr
              maxAns   = clamp 1 200 rawMaxAns
              maxDepth = clamp 1 15 rawMaxDepth
              tree     = buildTree prog goal
              (answers, truncated, steps) = solveBounded strat maxAns maxStepBudget tree
          in jsonObj
               [ ("ok", jsonBool True)
               , ("strategy", jsonStr (show strat))
               , ("clauseCount", jsonInt (length prog))
               , ("answers", jsonArr (map jsonSubst answers))
               , ("truncated", jsonBool truncated)
               , ("steps", jsonInt steps)
               , ("tree", serializeTree maxDepth tree)
               ]

runUnifyJson :: String -> String
runUnifyJson eqStr =
  case parseEquationsStr eqStr of
    Left err -> jsonError ("Unify parse error: " ++ err)
    Right eqs ->
      case unifyAll eqs of
        Nothing -> jsonObj
          [ ("ok", jsonBool True)
          , ("unified", jsonBool False)
          , ("pretty", jsonStr "false. (failed to unify / occurs check)")
          , ("bindings", jsonArr [])
          ]
        Just mgu -> jsonObj
          [ ("ok", jsonBool True)
          , ("unified", jsonBool True)
          , ("pretty", jsonStr (prettySubst mgu))
          , ("bindings", jsonArr (map jsonBinding mgu))
          ]

runAstJson :: String -> String
runAstJson termStr =
  case parseTermStr termStr of
    Left err -> jsonError ("Term parse error: " ++ err)
    Right term -> jsonObj
      [ ("ok", jsonBool True)
      , ("prolog", jsonStr (prettyTerm term))
      , ("haskell", jsonStr (show term))
      , ("ast", serializeTerm term)
      ]
