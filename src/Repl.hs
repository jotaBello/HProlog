{-# LANGUAGE CPP #-}
{-|
Module      : Repl
Description : Pure shared REPL state, command dispatcher, and formatters
License     : MIT

Centralizes all pure REPL logic shared between the native CLI ('app/cli/Main.hs')
and the WebAssembly reactor ('app/wasm/Main.hs') so both frontends behave 1:1.
-}
module Repl
  ( hprologVersion
  , LoadedFile(..)
  , ReplState(..)
  , OutputKind(..)
  , OutputItem(..)
  , ReplEffect(..)
  , initialState
  , currentProgram
  , hprologInfo
  , bannerLines
  , helpLines
  , formatPrompt
  , formatAnswer
  , formatLimitMessage
  , formatParseError
  , loadProgramBuffer
  , upsertLoadedFile
  , handleReplInput
  , trim
  ) where

import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf, nub)
import Text.Read (readMaybe)

import Syntax (Term(..), Program, Goal, Subst, varsInTerm)
import Unify (unifyAll)
import Solver (extractAnswerFor)
import Search (SearchResult(..), Strategy(..), buildTree, defaultStepLimit, solveWithLimit)
import Pretty
  ( prettyTerm
  , prettyClause
  , prettyProgram
  , prettySubst
  , prettyTree
  )
import Parser
  ( parseProgram
  , parseClauseStr
  , parseGoalStr
  , parseTermStr
  , parseEquationsStr
  )

-- ============================================================================
-- 1. REPL State & Pure Effect Protocol
-- ============================================================================

data LoadedFile = LoadedFile
  { lfCanonical :: FilePath
  , lfDisplay   :: FilePath
  , lfClauses   :: Program
  }

data ReplState = ReplState
  { stLoadedFiles  :: [LoadedFile]
  , stAsserted     :: Program
  , stStrategy     :: Strategy
  , stShowStrategy :: Bool
  }

data OutputKind
  = OutPlain
  | OutInfo
  | OutTrue
  | OutFalse
  | OutAnswer
  | OutLimit
  | OutError
  | OutTree
  | OutListing
  deriving (Eq, Show)

data OutputItem = OutputItem
  { oiKind :: OutputKind
  , oiText :: String
  } deriving (Eq, Show)

data ReplEffect
  = EffDone [OutputItem] ReplState
  | EffQuery [SearchResult] ReplState
  | EffClear ReplState
  | EffQuit ReplState
  | EffLoadFiles Bool [FilePath] ReplState
  | EffLoadOne FilePath ReplState
  | EffReloadAll ReplState

initialState :: ReplState
initialState = ReplState
  { stLoadedFiles  = []
  , stAsserted     = []
  , stStrategy     = DFS
  , stShowStrategy = False
  }

currentProgram :: ReplState -> Program
currentProgram st = concatMap lfClauses (stLoadedFiles st) ++ stAsserted st

-- | Single source of truth for the HProlog version, populated from
-- @hprolog.cabal@ via Cabal's @CURRENT_PACKAGE_VERSION@ macro.
hprologVersion :: String
#ifdef CURRENT_PACKAGE_VERSION
hprologVersion = CURRENT_PACKAGE_VERSION
#else
hprologVersion = "dev"
#endif

hprologInfo :: String
hprologInfo = "HProlog " ++ hprologVersion ++ " — Pure Haskell Prolog Interpreter."

bannerLines :: [String]
bannerLines =
  [ hprologInfo
  , "Type ':help' for commands or enter a query directly."
  ]

formatPrompt :: ReplState -> String
formatPrompt st =
  if stShowStrategy st
    then "[" ++ show (stStrategy st) ++ "]" ++ " ?- "
    else " ?- "

formatAnswer :: Subst -> OutputItem
formatAnswer [] = OutputItem OutTrue ("  " ++ prettySubst [])
formatAnswer s  = OutputItem OutAnswer ("  " ++ prettySubst s)

formatLimitMessage :: Strategy -> Int -> String
formatLimitMessage DFS n =
  "Step limit reached (" ++ show n ++ " steps). Try ':bfs' to avoid deep/infinite branches."
formatLimitMessage BFS n =
  "Step limit reached (" ++ show n ++ " steps)."

-- ============================================================================
-- 2. Command & Query Dispatch
-- ============================================================================

handleReplInput :: ReplState -> String -> ReplEffect
handleReplInput st raw =
  case trim raw of
    "" -> EffDone [] st
    (':' : rest) -> handleMetaCommand st (splitCmd rest)
    trimmed ->
      let line = trim (stripLineComment trimmed)
      in if null line
           then EffDone [] st
           else case stripTrailingDot line of
             "halt"    -> EffQuit st
             "listing" -> EffDone [listingItem st] st
             "make"    -> EffReloadAll st
             _         ->
               case parseGoalStr line of
                 Right goal -> handleGoal st goal
                 Left err   ->
                   case parseConsultPaths line of
                     Just files -> EffLoadFiles False files st
                     Nothing    -> EffDone [OutputItem OutError (formatParseError err)] st

handleMetaCommand :: ReplState -> (String, String) -> ReplEffect
handleMetaCommand st (cmd, arg) =
  case cmd of
    "q"       -> EffQuit st
    "quit"    -> EffQuit st
    "h"       -> EffDone [OutputItem OutPlain helpText] st
    "help"    -> EffDone [OutputItem OutPlain helpText] st
    "ls"      -> EffDone [listingItem st] st
    "listing" -> EffDone [listingItem st] st
    "clear"   -> EffClear st
    "reset"   ->
      EffDone
        [OutputItem OutInfo "Knowledge base cleared."]
        st { stLoadedFiles = [], stAsserted = [] }
    "dfs"     ->
      EffDone
        [OutputItem OutInfo "Strategy switched to DFS (depth-first search)."]
        st { stStrategy = DFS }
    "bfs"     ->
      EffDone
        [OutputItem OutInfo "Strategy switched to BFS (breadth-first search)."]
        st { stStrategy = BFS }
    "strategy" -> toggleStrategy st arg
    "l"       -> EffLoadOne arg st
    "load"    -> EffLoadOne arg st
    "r"       -> EffReloadAll st
    "reload"  -> EffReloadAll st
    "a"       -> assertClause st arg
    "assert"  -> assertClause st arg
    "ast"     -> EffDone (showAst arg) st
    "unify"   -> EffDone (showUnify arg) st
    "t"       -> EffDone (showTree st arg) st
    "tree"    -> EffDone (showTree st arg) st
    _         ->
      EffDone [OutputItem OutError ("Unknown command ':" ++ cmd ++ "'. Type ':help'.")] st

toggleStrategy :: ReplState -> String -> ReplEffect
toggleStrategy st arg =
  case arg of
    ""     -> setShow (not (stShowStrategy st))
    "show" -> setShow True
    "hide" -> setShow False
    _      -> EffDone [OutputItem OutError "Usage: :strategy [show|hide]"] st
  where
    setShow True =
      EffDone
        [OutputItem OutInfo ("Search strategy will be shown in prompt (" ++ show (stStrategy st) ++ ").")]
        st { stShowStrategy = True }
    setShow False =
      EffDone
        [OutputItem OutInfo "Search strategy hidden from prompt."]
        st { stShowStrategy = False }

handleGoal :: ReplState -> Goal -> ReplEffect
handleGoal st [Struct "consult" [Struct file []]] =
  EffLoadOne file st
handleGoal st [listTerm@(Struct "." [_, _])] =
  case extractAtomList listTerm of
    Just files | not (null files) -> EffLoadFiles False files st
    _ -> runQueryEffect st [listTerm]
handleGoal st goal =
  runQueryEffect st goal

runQueryEffect :: ReplState -> Goal -> ReplEffect
runQueryEffect st goal =
  EffQuery (solveWithLimit (stStrategy st) defaultStepLimit (currentProgram st) goal) st

-- ============================================================================
-- 3. Execution & Inspection Helpers
-- ============================================================================

assertClause :: ReplState -> String -> ReplEffect
assertClause st "" =
  EffDone
    [OutputItem OutError "Usage: :assert <fact or rule>.  e.g. :assert parent(luis, ana)."]
    st
assertClause st input =
  case parseClauseStr input of
    Left err -> EffDone [OutputItem OutError (formatParseError err)] st
    Right cl ->
      EffDone
        [OutputItem OutInfo ("Added: " ++ prettyClause cl)]
        st { stAsserted = stAsserted st ++ [cl] }

showAst :: String -> [OutputItem]
showAst "" = [OutputItem OutError "Usage: :ast <term>  e.g. :ast [1, 2, X]"]
showAst input =
  case parseTermStr input of
    Left err   -> [OutputItem OutError (formatParseError err)]
    Right term ->
      [ OutputItem OutPlain ("  Prolog : " ++ prettyTerm term)
      , OutputItem OutPlain ("  Haskell: " ++ show term)
      ]

showUnify :: String -> [OutputItem]
showUnify "" = [OutputItem OutError "Usage: :unify <t1 = t2, ...>  e.g. :unify f(X) = f(a), Y = g(X)"]
showUnify input =
  case parseEquationsStr input of
    Left err  -> [OutputItem OutError (formatParseError err)]
    Right eqs ->
      case unifyAll eqs of
        Nothing -> [OutputItem OutFalse "  false. (failed to unify / occurs check)"]
        Just s  ->
          let eqVars = nub (concatMap (\(t1, t2) -> varsInTerm t1 ++ varsInTerm t2) eqs)
          in [OutputItem OutAnswer ("  MGU: " ++ prettySubst (extractAnswerFor eqVars s))]

showTree :: ReplState -> String -> [OutputItem]
showTree st input =
  case parseTreeArgs input of
    Left err -> [OutputItem OutError err]
    Right (depth, goalStr) ->
      case parseGoalStr goalStr of
        Left err   -> [OutputItem OutError (formatParseError err)]
        Right goal ->
          [OutputItem OutTree (dropTrailingNewline (prettyTree depth (buildTree (currentProgram st) goal)))]

parseTreeArgs :: String -> Either String (Int, String)
parseTreeArgs raw =
  case break isSpace (trim raw) of
    ("", _) -> Left treeUsage
    (tok, rest)
      | all isDigit tok ->
          let goalStr = trim rest
          in case readMaybe tok :: Maybe Integer of
               Just n
                 | n >= 0 && n <= toInteger (maxBound :: Int) ->
                     if null goalStr
                       then Left treeUsage
                       else Right (fromInteger n, goalStr)
               _ -> Left "Depth must be a non-negative integer."
      | "-" `isPrefixOf` tok && not (null (drop 1 tok)) && all isDigit (drop 1 tok) ->
          Left "Depth must be a non-negative integer."
      | otherwise ->
          Right (defaultTreeDepth, trim raw)
  where
    defaultTreeDepth = 5
    treeUsage = "Usage: :tree [depth] <goal>  e.g. :tree 4 abueloDe(X, Y)"

listingItem :: ReplState -> OutputItem
listingItem st =
  case currentProgram st of
    [] -> OutputItem OutInfo "(Knowledge base is empty)"
    p  -> OutputItem OutListing (dropTrailingNewline (prettyProgram p))

-- ============================================================================
-- 4. Buffer & File Helpers
-- ============================================================================

-- | Replaces the loaded file buffer with parsed clauses from memory (used by
-- the browser editor) while preserving clauses added with @:assert@.
loadProgramBuffer :: FilePath -> String -> ReplState -> (Either String Int, ReplState)
loadProgramBuffer name src st =
  case parseProgram src of
    Left err -> (Left (formatParseError err), st)
    Right clauses ->
      let entry = LoadedFile name name clauses
      in (Right (length clauses), st { stLoadedFiles = [entry] })

upsertLoadedFile :: LoadedFile -> [LoadedFile] -> [LoadedFile]
upsertLoadedFile entry [] = [entry]
upsertLoadedFile entry (lf : rest)
  | lfCanonical lf == lfCanonical entry = entry : rest
  | otherwise = lf : upsertLoadedFile entry rest

-- ============================================================================
-- 5. Small Helpers & Help Text
-- ============================================================================

formatParseError :: String -> String
formatParseError err
  | "Lexical error:" `isPrefixOf` err = err
  | otherwise                         = "Syntax error: " ++ err

extractAtomList :: Term -> Maybe [String]
extractAtomList (Struct "[]" [])                  = Just []
extractAtomList (Struct "." [Struct name [], tl]) = (name :) <$> extractAtomList tl
extractAtomList _                                 = Nothing

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

dropTrailingNewline :: String -> String
dropTrailingNewline s =
  case reverse s of
    ('\n' : rest) -> reverse rest
    _             -> s

stripLineComment :: String -> String
stripLineComment [] = []
stripLineComment ('\'' : cs) = '\'' : copyQuoted cs
  where
    copyQuoted ('\'' : '\'' : rest) = '\'' : '\'' : copyQuoted rest
    copyQuoted ('\'' : rest)        = '\'' : stripLineComment rest
    copyQuoted (c : rest)            = c : copyQuoted rest
    copyQuoted []                    = []
stripLineComment ('%' : _) = []
stripLineComment (c : cs)  = c : stripLineComment cs

-- Allows unquoted file paths containing '/' or '.' in REPL [file]. and consult(file).
-- Only invoked when parseGoalStr fails, keeping the Prolog parser itself strict.
parseConsultPaths :: String -> Maybe [FilePath]
parseConsultPaths raw =
  let s = stripTrailingDot raw
  in if "consult(" `isPrefixOf` s && ")" `isSuffixOf` s
       then let inner = trim (drop 8 (init s))
            in if isUnquotedPath inner then Just [inner] else Nothing
       else if "[" `isPrefixOf` s && "]" `isSuffixOf` s
         then let inner = trim (drop 1 (init s))
                  parts = map trim (splitOnComma inner)
              in if not (null inner) && all isUnquotedPath parts
                   then Just parts
                   else Nothing
         else Nothing
  where
    isUnquotedPath p =
      not (null p) && all (\c -> not (isSpace c) && c `notElem` "':(),[]|=%") p

    splitOnComma :: String -> [String]
    splitOnComma str =
      case break (== ',') str of
        (chunk, [])       -> [chunk]
        (chunk, _ : rest) -> chunk : splitOnComma rest

stripTrailingDot :: String -> String
stripTrailingDot s =
  case reverse s of
    ('.' : rest) -> trim (reverse rest)
    _            -> s

splitCmd :: String -> (String, String)
splitCmd s =
  let (cmd, rest) = break isSpace (trim s)
  in (cmd, trim rest)

helpLines :: [String]
helpLines =
  [ hprologInfo
  , ""
  , "Prolog syntax:"
  , "  <query>.               Run a query (use ';' for more answers)"
  , "  [file].                Load file.pl into the knowledge base"
  , "  consult(file).         Same as [file]."
  , "  make.                  Reload all loaded .pl files"
  , "  listing.               Show all loaded clauses"
  , "  halt.                  Exit"
  , ""
  , "Knowledge base:"
  , "  :load <file.pl>        Load a .pl file (:l)"
  , "  :reload                Reload loaded files (:r)"
  , "  :assert <clause>.      Add a fact or rule live (:a)"
  , "  :listing               Show all loaded clauses (:ls)"
  , "  :reset                 Reset the knowledge base"
  , ""
  , "Search:"
  , "  :dfs / :bfs            Switch search strategy (DFS vs BFS)"
  , "  :strategy [show|hide]  Show or hide strategy in prompt"
  , "  :ast <term>            Show internal Haskell AST vs Prolog syntax"
  , "  :unify <t1 = t2, ...>  Run unifyAll directly (with occurs check)"
  , "  :tree [depth] <goal>   Show the SLD derivation tree (:t)"
  , ""
  , "Session:"
  , "  :clear                 Clear the console screen"
  , "  :help                  Show this help message (:h)"
  , "  :quit                  Exit (:q)"
  ]

helpText :: String
helpText = unlines helpLines
