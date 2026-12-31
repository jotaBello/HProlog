{-# LANGUAGE CPP #-}
module Main where

import Control.Exception (IOException, displayException, try)
import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf, isSuffixOf, nub)
import Text.Read (readMaybe)
import System.Directory (canonicalizePath)
import System.Environment (getArgs)
import System.IO (hFlush, readFile', stdout)
import System.IO.Error (isDoesNotExistError)

import Control.Monad.IO.Class (liftIO)
import System.Console.Haskeline
  ( InputT
  , defaultSettings
  , getHistory
  , getInputLine
  , haveTerminalUI
  , outputStrLn
  , putHistory
  , runInputT
  )

import Syntax (Term(..), Program, Goal, Subst, varsInTerm)
import Unify (unifyAll)
import Solver (extractAnswerFor)
import Search (Strategy(..), buildTree, solveWith)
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

hprologVersion :: String
#ifdef CURRENT_PACKAGE_VERSION
hprologVersion = CURRENT_PACKAGE_VERSION
#else
hprologVersion = "dev"
#endif

hprologInfo :: String
hprologInfo = "HProlog " ++ hprologVersion ++ " — Pure Haskell Prolog Interpreter."

-- ============================================================================
-- 1. REPL State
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

initialState :: ReplState
initialState = ReplState
  { stLoadedFiles  = []
  , stAsserted     = []
  , stStrategy     = DFS
  , stShowStrategy = False
  }

currentProgram :: ReplState -> Program
currentProgram st = concatMap lfClauses (stLoadedFiles st) ++ stAsserted st

-- ============================================================================
-- 2. Entry Point & Main Loop
-- ============================================================================

main :: IO ()
main = do
  putStrLn hprologInfo
  putStrLn "Type ':help' for commands or enter a query directly."
  args <- getArgs
  st0 <- loadFilesReplace initialState args

  runInputT defaultSettings (replLoop st0)

replLoop :: ReplState -> InputT IO ()
replLoop st = do
  let prompt = if stShowStrategy st
                 then "[" ++ show (stStrategy st) ++ "]" ++ " ?- "
                 else " ?- "
  mLine <- getInputLine prompt
  case mLine of
    Nothing   -> outputStrLn ""
    Just line -> handleInput st (trim line)

-- ============================================================================
-- 3. Command & Query Dispatch
-- ============================================================================

handleInput :: ReplState -> String -> InputT IO ()
handleInput st "" = replLoop st
handleInput st (':' : rest) = handleMetaCommand st (splitCmd rest)
handleInput st rawLine =
  let line = trim (stripLineComment rawLine)
  in if null line
       then replLoop st
       else case stripTrailingDot line of
         "halt"    -> pure ()
         "listing" -> liftIO (printListing st) >> replLoop st
         "make"    -> liftIO (reloadAll st) >>= replLoop
         _         ->
           case parseGoalStr line of
             Right goal -> handleGoal st goal
             Left err   ->
               case parseConsultPaths line of
                 Just files -> liftIO (loadFilesAppend st files) >>= replLoop
                 Nothing    -> outputStrLn (formatParseError err) >> replLoop st

handleMetaCommand :: ReplState -> (String, String) -> InputT IO ()
handleMetaCommand st (cmd, arg) =
  case cmd of
    "q"       -> pure ()
    "quit"    -> pure ()
    "h"       -> liftIO printHelp >> replLoop st
    "help"    -> liftIO printHelp >> replLoop st
    "ls"      -> liftIO (printListing st) >> replLoop st
    "listing" -> liftIO (printListing st) >> replLoop st
    "clear"   -> liftIO clearScreen >> replLoop st
    "reset"   -> do
      outputStrLn "Knowledge base cleared."
      replLoop st { stLoadedFiles = [], stAsserted = [] }
    "dfs"     -> do
      outputStrLn "Strategy switched to DFS (depth-first search)."
      replLoop st { stStrategy = DFS }
    "bfs"     -> do
      outputStrLn "Strategy switched to BFS (breadth-first search)."
      replLoop st { stStrategy = BFS }
    "strategy" -> toggleStrategy st arg >>= replLoop
    "l"       -> liftIO (loadOneFile st arg) >>= replLoop
    "load"    -> liftIO (loadOneFile st arg) >>= replLoop
    "r"       -> liftIO (reloadAll st) >>= replLoop
    "reload"  -> liftIO (reloadAll st) >>= replLoop
    "a"       -> liftIO (assertClause st arg) >>= replLoop
    "assert"  -> liftIO (assertClause st arg) >>= replLoop
    "ast"     -> liftIO (showAst arg) >> replLoop st
    "unify"   -> liftIO (showUnify arg) >> replLoop st
    "t"       -> liftIO (showTree st arg) >> replLoop st
    "tree"    -> liftIO (showTree st arg) >> replLoop st
    _         -> do
      outputStrLn ("Unknown command ':" ++ cmd ++ "'. Type ':help'.")
      replLoop st

toggleStrategy :: ReplState -> String -> InputT IO ReplState
toggleStrategy st arg =
  case arg of
    ""     -> setShow (not (stShowStrategy st))
    "show" -> setShow True
    "hide" -> setShow False
    _      -> do
      outputStrLn "Usage: :strategy [show|hide]"
      pure st
  where
    setShow True = do
      outputStrLn ("Search strategy will be shown in prompt (" ++ show (stStrategy st) ++ ").")
      pure st { stShowStrategy = True }
    setShow False = do
      outputStrLn "Search strategy hidden from prompt."
      pure st { stShowStrategy = False }

handleGoal :: ReplState -> Goal -> InputT IO ()
handleGoal st [Struct "consult" [Struct file []]] =
  liftIO (loadOneFile st file) >>= replLoop
handleGoal st [listTerm@(Struct "." [_, _])] =
  case extractAtomList listTerm of
    Just files | not (null files) -> liftIO (loadFilesAppend st files) >>= replLoop
    _ -> runQuery st [listTerm]
handleGoal st goal =
  runQuery st goal

-- ============================================================================
-- 4. Execution & Inspection Actions
-- ============================================================================

runQuery :: ReplState -> Goal -> InputT IO ()
runQuery st goal = do
  keepGoing <- stepAnswers (solveWith (stStrategy st) (currentProgram st) goal)
  if keepGoing then replLoop st else pure ()

-- Lazily prints one answer at a time through Haskeline; never forces 'rest' until ';'.
-- Returns False if EOF was reached while waiting for user input.
stepAnswers :: [Subst] -> InputT IO Bool
stepAnswers [] = outputStrLn "false." >> pure True
stepAnswers answers = go answers
  where
    go [] = outputStrLn "false." >> pure True
    go (s : rest) = do
      hist <- getHistory
      isTTY <- haveTerminalUI
      mCmd <- getInputLine ("  " ++ prettySubst s)
      putHistory hist
      case mCmd of
        Nothing -> outputStrLn "" >> pure False
        Just cmd -> do
          if not isTTY then outputStrLn "" else pure ()
          if trim cmd == ";"
            then go rest
            else pure True

assertClause :: ReplState -> String -> IO ReplState
assertClause st "" = do
  putStrLn "Usage: :assert <fact or rule>.  e.g. :assert parent(luis, ana)."
  pure st
assertClause st input =
  case parseClauseStr input of
    Left err -> putStrLn (formatParseError err) >> pure st
    Right cl -> do
      putStrLn ("Added: " ++ prettyClause cl)
      pure st { stAsserted = stAsserted st ++ [cl] }

showAst :: String -> IO ()
showAst "" = putStrLn "Usage: :ast <term>  e.g. :ast [1, 2, X]"
showAst input =
  case parseTermStr input of
    Left err   -> putStrLn (formatParseError err)
    Right term -> do
      putStrLn ("  Prolog : " ++ prettyTerm term)
      putStrLn ("  Haskell: " ++ show term)

showUnify :: String -> IO ()
showUnify "" = putStrLn "Usage: :unify <t1 = t2, ...>  e.g. :unify f(X) = f(a), Y = g(X)"
showUnify input =
  case parseEquationsStr input of
    Left err  -> putStrLn (formatParseError err)
    Right eqs ->
      case unifyAll eqs of
        Nothing -> putStrLn "  false. (failed to unify / occurs check)"
        Just s  ->
          let eqVars = nub (concatMap (\(t1, t2) -> varsInTerm t1 ++ varsInTerm t2) eqs)
          in putStrLn ("  MGU: " ++ prettySubst (extractAnswerFor eqVars s))

showTree :: ReplState -> String -> IO ()
showTree st input =
  case parseTreeArgs input of
    Left err -> putStrLn err
    Right (depth, goalStr) ->
      case parseGoalStr goalStr of
        Left err   -> putStrLn (formatParseError err)
        Right goal -> putStr (prettyTree depth (buildTree (currentProgram st) goal))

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

printListing :: ReplState -> IO ()
printListing st =
  case currentProgram st of
    [] -> putStrLn "(Knowledge base is empty)"
    p  -> putStr (prettyProgram p)

-- ============================================================================
-- 5. File Loading (.pl files)
-- ============================================================================

loadOneFile :: ReplState -> FilePath -> IO ReplState
loadOneFile st "" = putStrLn "Usage: :load <file.pl>" >> pure st
loadOneFile st path = do
  res <- readAndParseFile path
  case res of
    Left err -> putStrLn err >> pure st
    Right (realPath, clauses) -> do
      canonPath <- resolveCanonical realPath
      let entry = LoadedFile canonPath realPath clauses
          exists = any (\lf -> lfCanonical lf == canonPath) (stLoadedFiles st)
          files' = upsertLoadedFile entry (stLoadedFiles st)
          verb = if exists then "Reloaded" else "Loaded"
      putStrLn (verb ++ " '" ++ realPath ++ "' (" ++ show (length clauses) ++ " clauses).")
      pure st { stLoadedFiles = files' }

upsertLoadedFile :: LoadedFile -> [LoadedFile] -> [LoadedFile]
upsertLoadedFile entry [] = [entry]
upsertLoadedFile entry (lf : rest)
  | lfCanonical lf == lfCanonical entry = entry : rest
  | otherwise = lf : upsertLoadedFile entry rest

resolveCanonical :: FilePath -> IO FilePath
resolveCanonical p = do
  res <- try (canonicalizePath p) :: IO (Either IOException FilePath)
  pure (either (const p) id res)

loadFilesAppend :: ReplState -> [FilePath] -> IO ReplState
loadFilesAppend st []       = pure st
loadFilesAppend st (f : fs) = do
  st' <- loadOneFile st f
  loadFilesAppend st' fs

loadFilesReplace :: ReplState -> [FilePath] -> IO ReplState
loadFilesReplace st [] = pure st
loadFilesReplace st files =
  loadFilesAppend st { stLoadedFiles = [], stAsserted = [] } files

reloadAll :: ReplState -> IO ReplState
reloadAll st =
  case stLoadedFiles st of
    []    -> putStrLn "No loaded files to reload." >> pure st
    files -> do
      results <- mapM reloadEntry files
      let errors = [ err | Left err <- results ]
      if null errors
        then do
          let loaded = [ lf | Right lf <- results ]
          mapM_ (\lf -> putStrLn ("Loaded '" ++ lfDisplay lf ++ "' (" ++ show (length (lfClauses lf)) ++ " clauses).")) loaded
          case length (stAsserted st) of
            0 -> pure ()
            n -> putStrLn ("Kept " ++ show n ++ " asserted clause(s).")
          pure st { stLoadedFiles = loaded }
        else do
          mapM_ putStrLn errors
          pure st
  where
    reloadEntry :: LoadedFile -> IO (Either String LoadedFile)
    reloadEntry lf = do
      res <- readAndParseFile (lfDisplay lf)
      case res of
        Left err -> pure (Left err)
        Right (realPath, clauses) -> do
          canonPath <- resolveCanonical realPath
          pure (Right (LoadedFile canonPath realPath clauses))

readAndParseFile :: FilePath -> IO (Either String (FilePath, Program))
readAndParseFile path = do
  attempt <- tryRead path
  case attempt of
    Right content -> parseLoaded path content
    Left err
      | isDoesNotExistError err ->
          if ".pl" `isSuffixOf` path
            then pure (Left ("Could not open '" ++ path ++ "'."))
            else do
              let withExt = path ++ ".pl"
              attempt2 <- tryRead withExt
              case attempt2 of
                Right content -> parseLoaded withExt content
                Left err2
                  | isDoesNotExistError err2 ->
                      pure (Left ("Could not open '" ++ path ++ "' or '" ++ withExt ++ "'."))
                  | otherwise ->
                      pure (Left ("Could not read '" ++ withExt ++ "': " ++ displayException err2))
      | otherwise ->
          pure (Left ("Could not read '" ++ path ++ "': " ++ displayException err))
  where
    tryRead :: FilePath -> IO (Either IOException String)
    tryRead p = try (readFile' p)

    parseLoaded :: FilePath -> String -> IO (Either String (FilePath, Program))
    parseLoaded realPath content =
      case parseProgram content of
        Left err      -> pure (Left ("Error parsing '" ++ realPath ++ "': " ++ formatParseError err))
        Right clauses -> pure (Right (realPath, clauses))

-- ============================================================================
-- 6. Small Helpers & Help Text
-- ============================================================================

formatParseError :: String -> String
formatParseError err
  | "Lexical error:" `isPrefixOf` err = err
  | otherwise                         = "Syntax error: " ++ err

clearScreen :: IO ()
clearScreen = putStr "\ESC[2J\ESC[3J\ESC[H" >> hFlush stdout

extractAtomList :: Term -> Maybe [String]
extractAtomList (Struct "[]" [])                  = Just []
extractAtomList (Struct "." [Struct name [], tl]) = (name :) <$> extractAtomList tl
extractAtomList _                                 = Nothing

trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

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

printHelp :: IO ()
printHelp = putStr $ unlines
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
  , ""
  ]