module Test.Scratch2 where

import Node.Z.Prelude

import Data.Lens (to)
import Debug (traceM)
import Z.Z.Define.Generic
  ( X
  , X_
  , alter
  , assign
  , lookup
  , over'
  , self
  , update
  , view'
  )
import Z.Z.Define.X.Index (xEval, xEval_, xRunR, xThrow, xThrow_, xTry)
import Z.Z.Eff.Dict (Dict, XDict, dict'collect)
import Z.Z.Eff.Ref (XRef)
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
    nextRes <- mapL ((<>) "...") <$> xTry @X_ @String do xThrow_ @X_ "asdfasdf"
    traceM { nextRes }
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
  traceM $ dict'collect [] # lookup ""
  pure $ ctxS'run do
    xEval @"s" @(XRef { a :: Int }) { a: 4444 } do
      xRunR @"r" { a: 55555 } do
        traceM "... Generics ...................................."
        r <- self @"r"
        s <- self @"s"
        traceM { r, s }
        over' @"a" @"s" inc
        ra <- view' @"a" @"r"
        sa <- view' @"a" @"s"
        traceM { ra, sa }
        traceM "^^^ Generics ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^"
    xEval @X_ @(XRef Int) 42068 do
      update @X_ inc
      updated <- self @X_
      traceM { updated }
    xRunR @"asdf" "asdfasdf" do
      v <- self @"asdf" <#> (<>) "...!!!!!!!.."
      traceM { v }
    xEval_ @X_ @(XDict String Int) do
      preAlt <- lookup @X_ "sdf"
      --eAlt <- x_ # lookup "sdf"
      --eAlt <- lookup @X_ "sdf"
      --eAlt <- x @"_" # lookup "sdf"
      --eAlt <- lookup @(X "_") "sdf"
      alter @X_ "sdf" (\_ -> Just 346)
      --stAlt <- xLookup @"_" "sdf"
      --stAlt <- lookup @(X "_") "sdf"
      postAlt <- lookup @"_" "sdf"
      traceM { preAlt, postAlt }
      pure unit
  traceM $ "-------  DONE   ---   alter   ------------------------"
  traceM $ self { a: 23 }
  traceM $ over' @"a" inc $ assign { a: 267 } { a: 23 }
  traceM $ view' @"a" { a: 23 }
  traceM $ update inc 9999991

traceThing :: forall m. Monad m => { a :: Int, b :: String } -> m Unit
traceThing = traceM
