module Test.Scratch2 where

import Node.Z.Prelude

import Debug (traceM)
import Z.Z.Define.X.Index (xThrow, xThrow_)
import Z.Z.Record (rec'complete)
import Z.Z.Run2
  ( RunA
  , RunS
  , ctx'expand
  , ctx'expandSync
  , ctxA'run
  , ctxE'runAt
  , ctxR'askAt
  , ctxR'runAt
  , ctxS'run
  )
import Z.Z.ThenableR2
  ( async'run_
  , thenableR'ask
  , thenableR'runAsync
  , thenableR'sync
  , thenableR'try
  )

main :: Effect Unit
main = do
  let x = unit
  traceM { x }
  pure $ thenableR'sync 2 do
    tried <- thenableR'try do
      res1 <- thenableR'ask
      res2 <- thenableR'ask
      pure $ res1 + res2
    traceM { tried }
  {-
  let traceWith tag v = traceM (tag /\ v)
  let traceWith2 tag v = traceM (tag /\ v)
  thenableR'runAsync 2 (traceWith "succ") (traceWith2 "fail") do
    tried <- thenableR'try do
      res1 <- thenableR'ask
      res2 <- thenableR'ask
      pure $ res1 + res2
    traceM { tried }
  -}
  pure $ ctxS'run do
    traceM "SYNC"
    ctxR'runAt @"a" 123 do
      v <- ctx'expandSync (pure 1 :: RunS () Int)
      aVal <- ctxR'askAt @"a" <#> (+) v
      traceM { aVal }
  async'run_ $ ctxA'run do
    traceM "ASYNC"
    ctxR'runAt @"a" 123 do
      v <- ctx'expandSync (pure 1 :: RunS () Int)
      aVal <- ctxR'askAt @"a" <#> (+) v
      traceM { aVal }
    triedV <- ctxE'runAt @"e" @Int do
      xThrow_ @"e" 213123
      pure "lololo"
    traceM { triedV }
  traceThing $ rec'complete {}

traceThing :: forall m. Monad m => { a :: Int, b :: String } -> m Unit
traceThing = traceM