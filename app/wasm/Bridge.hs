module Bridge
  ( WasmState(..)
  , initialWasmState
  , initResponse
  , loadProgramResponse
  , evalResponse
  , nextResponse
  , dismissResponse
  ) where

import Data.Char (ord)
import Data.List (intercalate)
import Numeric (showHex)

import Repl
  ( OutputItem(..)
  , OutputKind(..)
  , ReplEffect(..)
  , ReplState(..)
  , bannerLines
  , currentProgram
  , formatAnswer
  , formatLimitMessage
  , formatPrompt
  , handleReplInput
  , hprologVersion
  , initialState
  , loadProgramBuffer
  , trim
  )
import Search (SearchResult(..))

-- ============================================================================
-- 1. Session State
-- ============================================================================

-- Keeps the active lazy '[SearchResult]' tail unevaluated inside 'wsPending'
-- until the browser explicitly requests the next solution (';' / Next).
data WasmState = WasmState
  { wsRepl    :: !ReplState
  , wsPending :: !(Maybe [SearchResult])
  }

initialWasmState :: WasmState
initialWasmState = WasmState
  { wsRepl    = initialState
  , wsPending = Nothing
  }

-- ============================================================================
-- 2. Minimal Pure-Haskell JSON Helpers (zero extra dependencies)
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

kindName :: OutputKind -> String
kindName OutPlain   = "plain"
kindName OutInfo    = "info"
kindName OutTrue    = "true"
kindName OutFalse   = "false"
kindName OutAnswer  = "answer"
kindName OutLimit   = "limit"
kindName OutError   = "error"
kindName OutTree    = "tree"
kindName OutListing = "listing"

jsonItem :: OutputItem -> String
jsonItem item = jsonObj
  [ ("kind", jsonStr (kindName (oiKind item)))
  , ("text", jsonStr (oiText item))
  ]

buildResponse :: Bool -> Maybe String -> Bool -> [OutputItem] -> WasmState -> String
buildResponse ok mErr shouldClear items ws =
  let st = wsRepl ws
      waiting = case wsPending ws of
                  Just _  -> True
                  Nothing -> False
      base =
        [ ("ok", jsonBool ok)
        , ("prompt", jsonStr (formatPrompt st))
        , ("strategy", jsonStr (show (stStrategy st)))
        , ("showStrategy", jsonBool (stShowStrategy st))
        , ("clauseCount", jsonInt (length (currentProgram st)))
        , ("assertedCount", jsonInt (length (stAsserted st)))
        , ("waitingForMore", jsonBool waiting)
        , ("clear", jsonBool shouldClear)
        , ("items", jsonArr (map jsonItem items))
        ]
      withErr = case mErr of
                  Nothing  -> base
                  Just err -> ("error", jsonStr err) : base
  in jsonObj withErr

unavailableMsg :: String
unavailableMsg = "Command not available in browser demo."

-- ============================================================================
-- 3. Public JSON Entrypoints for the Web Worker
-- ============================================================================

initResponse :: WasmState -> (WasmState, String)
initResponse ws =
  let items = map (OutputItem OutInfo) bannerLines
  in (ws, jsonObj
       [ ("ok", jsonBool True)
       , ("version", jsonStr hprologVersion)
       , ("prompt", jsonStr (formatPrompt (wsRepl ws)))
       , ("strategy", jsonStr (show (stStrategy (wsRepl ws))))
       , ("showStrategy", jsonBool (stShowStrategy (wsRepl ws)))
       , ("clauseCount", jsonInt (length (currentProgram (wsRepl ws))))
       , ("assertedCount", jsonInt (length (stAsserted (wsRepl ws))))
       , ("waitingForMore", jsonBool False)
       , ("clear", jsonBool False)
       , ("items", jsonArr (map jsonItem items))
       ])

loadProgramResponse :: String -> String -> WasmState -> (WasmState, String)
loadProgramResponse name src ws =
  let (res, st') = loadProgramBuffer name src (wsRepl ws)
      ws' = WasmState { wsRepl = st', wsPending = Nothing }
  in case res of
       Left err -> (ws', buildResponse False (Just err) False [] ws')
       Right _  -> (ws', buildResponse True Nothing False [] ws')

evalResponse :: String -> WasmState -> (WasmState, String)
evalResponse raw ws =
  case (wsPending ws, trim raw) of
    (Just _, ";") -> nextResponse ws
    (Just _, "")  -> dismissResponse ws
    (_, line) ->
      case handleReplInput (wsRepl ws) line of
        EffDone items st' ->
          let ws' = WasmState { wsRepl = st', wsPending = Nothing }
          in (ws', buildResponse True Nothing False items ws')
        EffQuery results st' ->
          stepResults results st'
        EffClear st' ->
          let ws' = WasmState { wsRepl = st', wsPending = Nothing }
          in (ws', buildResponse True Nothing True [] ws')
        EffQuit st' ->
          unavailable st'
        EffLoadFiles _ _ st' ->
          unavailable st'
        EffLoadOne _ st' ->
          unavailable st'
        EffReloadAll st' ->
          unavailable st'
  where
    unavailable st' =
      let ws' = WasmState { wsRepl = st', wsPending = Nothing }
      in (ws', buildResponse True Nothing False [OutputItem OutError unavailableMsg] ws')

nextResponse :: WasmState -> (WasmState, String)
nextResponse ws =
  case wsPending ws of
    Nothing ->
      (ws, buildResponse True Nothing False [] ws)
    Just results ->
      stepResults results (wsRepl ws)

dismissResponse :: WasmState -> (WasmState, String)
dismissResponse ws =
  let ws' = WasmState { wsRepl = wsRepl ws, wsPending = Nothing }
  in (ws', buildResponse True Nothing False [] ws')

-- Forces only the head of the lazy SearchResult list, storing the unevaluated
-- tail inside 'wsPending' so subsequent ';' requests compute on demand.
stepResults :: [SearchResult] -> ReplState -> (WasmState, String)
stepResults [] st =
  let ws' = WasmState { wsRepl = st, wsPending = Nothing }
  in (ws', buildResponse True Nothing False [OutputItem OutFalse "false."] ws')
stepResults (LimitReached n : _) st =
  let ws' = WasmState { wsRepl = st, wsPending = Nothing }
      item = OutputItem OutLimit (formatLimitMessage (stStrategy st) n)
  in (ws', buildResponse True Nothing False [item] ws')
stepResults (Answer s : rest) st =
  let ws' = WasmState { wsRepl = st, wsPending = Just rest }
  in (ws', buildResponse True Nothing False [formatAnswer s] ws')
