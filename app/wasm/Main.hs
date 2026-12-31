{-# LANGUAGE ForeignFunctionInterface #-}
module Main where

import GHC.Wasm.Prim (JSString(..), fromJSString, toJSString)
import Bridge (runAstJson, runQueryJson, runUnifyJson)

foreign export javascript "hp_query" hpQuery
  :: JSString -> JSString -> JSString -> Int -> Int -> IO JSString

foreign export javascript "hp_unify" hpUnify
  :: JSString -> IO JSString

foreign export javascript "hp_ast" hpAst
  :: JSString -> IO JSString

hpQuery :: JSString -> JSString -> JSString -> Int -> Int -> IO JSString
hpQuery prog goal strat maxAns maxDepth =
  pure $ toJSString $
    runQueryJson
      (fromJSString prog)
      (fromJSString goal)
      (fromJSString strat)
      maxAns
      maxDepth

hpUnify :: JSString -> IO JSString
hpUnify eqs = pure $ toJSString $ runUnifyJson (fromJSString eqs)

hpAst :: JSString -> IO JSString
hpAst term = pure $ toJSString $ runAstJson (fromJSString term)

main :: IO ()
main = pure ()
