module Test.Scratch2 where

import Node.Z.Prelude

import Debug (traceM)
import Z.Z.Define.Generic (XAt(..), alter, lookup)
import Z.Z.Define.X.Index (xThrow, xThrow_)
import Z.Z.Define.X.Lodash (x_Eval_)
import Z.Z.Eff.Dict (XDict, dict'collect)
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

type X_ = XAt "_"

x_ ∷ XAt "_"
x_ = XAt (Proxy @"_")

class XAtPreempt p tIn tOut | p tIn -> tOut where
  xAtPreempt :: tIn -> tOut

instance
  XAtPreempt p (a1 -> XAt p -> res) (a1 -> res) where
  xAtPreempt f a1 = f a1 (XAt (Proxy @p))
else instance
  XAtPreempt p (a1 -> a2 -> XAt p -> res) (a1 -> a2 -> res) where
  xAtPreempt f a1 a2 = f a1 a2 (XAt (Proxy @p))
else instance
  XAtPreempt p (a1 -> a2 -> a3 -> XAt p -> res) (a1 -> a2 -> a3 -> res) where
  xAtPreempt f a1 a2 a3 = f a1 a2 a3 (XAt (Proxy @p))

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
  traceM $ "-------  START  ---   alter   ------------------------"
  traceM $ lookup "sdf" $ alter "sdf" (\_ -> Just 346) (dict'collect [])
  pure $ ctxS'run do
    x_Eval_ @(XDict String Int) do
      preAlt <- lookup @X_ "sdf"
      --eAlt <- x_ # lookup "sdf"
      --eAlt <- lookup @X_ "sdf"
      --eAlt <- x @"_" # lookup "sdf"
      --eAlt <- lookup @(X "_") "sdf"
      alter @X_ "sdf" (\_ -> Just 346)
      postAlt <- lookup @X_ "sdf"
      traceM { preAlt, postAlt }
      pure unit
  traceM $ "-------  DONE   ---   alter   ------------------------"

traceThing :: forall m. Monad m => { a :: Int, b :: String } -> m Unit
traceThing = traceM