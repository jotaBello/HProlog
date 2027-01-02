module Main where

import Control.Exception (IOException, displayException, try)
import Data.List (isSuffixOf)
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

import Parser (parseProgram)
import Pretty (prettySubst)
import Repl
  ( LoadedFile(..)
  , OutputItem(..)
  , ReplEffect(..)
  , ReplState(..)
  , bannerLines
  , formatLimitMessage
  , formatParseError
  , formatPrompt
  , handleReplInput
  , initialState
  , trim
  , upsertLoadedFile
  )
import Search (SearchResult(..), Strategy)
import Syntax (Program)

-- ============================================================================
-- 1. Entry Point & Main Loop
-- ============================================================================

main :: IO ()
main = do
  mapM_ putStrLn bannerLines
  args <- getArgs
  st0 <- loadFilesReplace initialState args
  runInputT defaultSettings (replLoop st0)

replLoop :: ReplState -> InputT IO ()
replLoop st = do
  mLine <- getInputLine (formatPrompt st)
  case mLine of
    Nothing   -> outputStrLn ""
    Just line -> dispatchEffect (handleReplInput st line)

dispatchEffect :: ReplEffect -> InputT IO ()
dispatchEffect (EffDone items st) = do
  liftIO (mapM_ (putStrLn . oiText) items)
  replLoop st
dispatchEffect (EffQuery results st) = do
  keepGoing <- stepAnswers (stStrategy st) results
  if keepGoing then replLoop st else pure ()
dispatchEffect (EffClear st) = do
  liftIO clearScreen
  replLoop st
dispatchEffect (EffQuit _) = pure ()
dispatchEffect (EffLoadFiles replace files st) =
  liftIO ((if replace then loadFilesReplace else loadFilesAppend) st files) >>= replLoop
dispatchEffect (EffLoadOne file st) =
  liftIO (loadOneFile st file) >>= replLoop
dispatchEffect (EffReloadAll st) =
  liftIO (reloadAll st) >>= replLoop

-- ============================================================================
-- 2. Lazy Answer Stepping
-- ============================================================================

-- Lazily prints one answer at a time through Haskeline; never forces 'rest' until ';'.
-- Returns False if EOF was reached while waiting for user input.
stepAnswers :: Strategy -> [SearchResult] -> InputT IO Bool
stepAnswers _ [] = outputStrLn "false." >> pure True
stepAnswers strat answers = go answers
  where
    go [] = outputStrLn "false." >> pure True
    go (LimitReached n : _) =
      outputStrLn (formatLimitMessage strat n) >> pure True
    go (Answer s : rest) = do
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

-- ============================================================================
-- 3. File Loading (.pl files)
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

clearScreen :: IO ()
clearScreen = putStr "\ESC[2J\ESC[3J\ESC[H" >> hFlush stdout
