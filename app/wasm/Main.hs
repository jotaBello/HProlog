{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import System.IO.Unsafe (unsafePerformIO)

import GHC.Wasm.Prim (JSString(..), fromJSString, toJSString)

import Bridge
  ( WasmState
  , dismissResponse
  , evalResponse
  , initResponse
  , initialWasmState
  , loadProgramResponse
  , nextResponse
  )

{-# NOINLINE stateRef #-}
stateRef :: IORef WasmState
stateRef = unsafePerformIO (newIORef initialWasmState)

runState :: (WasmState -> (WasmState, String)) -> IO JSString
runState f = do
  st <- readIORef stateRef
  let (st', json) = f st
  st' `seq` writeIORef stateRef st'
  pure (toJSString json)

foreign export javascript "hp_init" hpInit :: IO JSString

foreign export javascript "hp_load_program" hpLoadProgram
  :: JSString -> JSString -> IO JSString

foreign export javascript "hp_eval" hpEval
  :: JSString -> IO JSString

foreign export javascript "hp_next" hpNext :: IO JSString

foreign export javascript "hp_dismiss" hpDismiss :: IO JSString

hpInit :: IO JSString
hpInit = runState initResponse

hpLoadProgram :: JSString -> JSString -> IO JSString
hpLoadProgram name src =
  runState (loadProgramResponse (fromJSString name) (fromJSString src))

hpEval :: JSString -> IO JSString
hpEval input = runState (evalResponse (fromJSString input))

hpNext :: IO JSString
hpNext = runState nextResponse

hpDismiss :: IO JSString
hpDismiss = runState dismissResponse

main :: IO ()
main = pure ()
