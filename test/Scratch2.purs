module Test.Scratch2 where

import Node.Z.Prelude

import Data.Lens (to)
import Debug (traceM)
import Prim.Row as Row
import Prim.RowList (class RowToList, Cons, Nil, RowList)
import Prim.RowList as RL
import Record (union)
import Type.RowList (class ListToRow)
import Unsafe.Coerce (unsafeCoerce)
import Z.XDom2.Core (MDom, dom'withAdapter)
import Z.Z.Core (class SymbolEquals)
import Z.Z.Define.Core (defintion'uuid)
import Z.Z.Define.Default (class Def'Default, defDefault)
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
import Z.Z.Define.Instance
  ( DefL'InstFn
  , DefM'ClearAt
  , DefM'Filter
  , DefM'Insert
  , DefM'Lookup
  , DefM'SizeAt
  )
import Z.Z.Define.Monad
  ( (%-)
  , (%-/)
  , (%-\)
  , (%/)
  , (%\)
  )
import Z.Z.Eff.Dict (Dict, XDict, dict'collect)
import Z.Z.Eff.Ref (XRef)
import Z.Z.Id (IdentP'Hole)
import Z.Z.Record (rec'complete)
import Z.Z.Run2
  ( RunA
  , RunS
  , XExtractable
  , ctx'expand
  , ctx'expandSync
  , ctxA'run
  , ctxE'runAt
  , ctxR'askAt
  , ctxR'runAt
  , ctxR'runMerged
  , ctxS'run
  , ctxS'runFrom
  )
import Z.Z.ThenableR2
  ( async'run_
  , thenableR'ask
  , thenableR'runAsync
  , thenableR'sync
  , thenableR'try
  )
import Z.Z.X2.Core
  ( XRecord
  , xExtract
  , xExtractFrom
  , xExtractable
  , xExtractable'union
  , (@@/)
  )
import Z.Z.X2.Export
  ( _xThrow
  , xEval
  , xEval_
  , xExec
  , xRun
  , xRunR
  , xRunRMerged
  , xThrow
  , xTry
  )

useCloner
  :: forall x. XExtractable x -> XExtractable (a :: Int | x)
useCloner = xExtractable'union @(a :: Int)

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
    traceM ".............................................."
    traceM ".............................................."
    traceM "... ASYNC ...................................."
    traceM ".............................................."
    nextRes <- mapL ((<>) "...") <$> xTry @X_ @String do _xThrow @X_ "aasdf"
    traceM { nextRes }
    ctxR'runAt @"a" 123 do
      v <- ctx'expandSync (pure 1 :: RunS () Int)
      aVal <- ctxR'askAt @"a" <#> (+) v
      traceM { aVal }
    triedV <- ctxE'runAt @"e" @Int do
      _xThrow @"e" 213123
      pure "lololo"
    traceM { triedV }
  traceThing $ rec'complete {}
  traceM $ "-------  START  ---   alter   ------------------------"
  traceM $ lookup "sdf" $ alter "sdf" (\_ -> Just 346) (dict'collect [])
  traceM $ dict'collect [] # lookup ""
  pure $ ctxS'run do
    let initials = { s: { a: 4444 }, r: { a: 55555 } }
    xRes <- xExec @{ s :: XRef { a :: Int }, r :: { a :: Int } }
      initials
      do
        let cloned = xExtractable @(s :: XRef { a :: Int }, r :: { a :: Int })
        traceM "... Generics ...................................."
        r <- self @"r"
        s <- self @"s"
        traceM { r, s }
        over' @"a" @"s" inc
        ra <- view' @"a" @"r"
        sa <- view' @"a" @"s"
        traceM { ra, sa }
        xRunRMerged { r: "Hello", q: "q" } do
          r' <- self @"r"
          s' <- self @"s"
          traceM { r', s' }
        r'' <- self @"r"
        s'' <- self @"s"
        traceM { r'', s'' }
        traceM cloned
        traceM "^^^ Generics ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^"
    traceM { xRes }
    xRun @X_ @(XRef Int) 42068 %/ do
      update @X_ inc
      updated <- self @X_
      traceM { updated }
    xRunR @"asdf" "asdfasdf" do
      v <- self @"asdf" <#> (<>) "...!!!!!!!.."
      traceM { v }
    xRun @X_ @(XDict String Int) %-/ do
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
    xRunR @"b" 1 $ xRunR @"a" 2 $ xRunR @"a" 3 $ xRunR @"a" 4 do
      --`(@@/) @"b" @(XRef Int)` do
      2 `(@@/) @"b" @(XRef Int)` do
        let
          extractable = xExtractable'union @()
            $ xExtractable @(b :: XRef Int, a :: Int, a :: Int, b :: Int)
        extract1 <- xExtractFrom extractable
        -- extract1 <- xExtract @(b :: XRef Int, a :: Int, a :: Int)
        let
          ranV1 = ctxS'runFrom extract1 do
            a <- self @"a"
            b <- self @"b"
            traceM { a }
            pure $ "A:[ " <> show (a + 1) <> " ]  <|>  B:[ " <> show b <> " ]"
          ranV2 = ctxS'runFrom extract1 do
            a <- self @"a"
            b <- self @"b"
            traceM { a }
            pure $ "A:[ " <> show (a + 1) <> " ]  <|>  B:[ " <> show b <> " ]"
        traceM { ranV1, ranV2 }
  traceM $ "-------  DONE   ---   alter   ------------------------"
  traceM $ self { a: 23 }
  traceM $ over' @"a" inc $ assign { a: 267 } { a: 23 }
  traceM $ view' @"a" { a: 23 }
  traceM $ update inc 9999991
  traceM $ union { c: 1, d: 1, e: 1 } $ union { b: 2, c: 2, d: 2 }
    { a: 3, b: 3, c: 3 }
  traceM "... UUIDs ...................................."
  traceM $ defintion'uuid @(IFn DefM'Insert (Dict Int String) (Int /\ String))
  traceM $ defintion'uuid @(IFn DefM'Insert (Dict Int Int) (Int /\ Int))
  traceM $ defintion'uuid @(IFn DefM'Insert (Dict Int String) (Int /\ String))
  traceM $ defintion'uuid @(IFn DefM'Lookup (Dict Int String) Int)
  traceM $ defintion'uuid @(IFn DefM'SizeAt (Dict Int String) IdentP'Hole)
  traceM $ defintion'uuid @(IFn DefM'SizeAt (Array String) IdentP'Hole)
  traceM $ defintion'uuid @(IFn DefM'SizeAt (Maybe String) IdentP'Hole)

type IFn = DefL'InstFn

traceThing :: forall m. Monad m => { a :: Int, b :: String } -> m Unit
traceThing = traceM

tu
  :: forall @xn xi xo a
   . Union xn xi xo
  => Def'Default (Record xn)
  => (Record xo -> a)
  -> Record xi
  -> a
tu f ri = f (union defDefault ri)

tug :: forall xn xi a. (Record (a :: Int | xi) -> a) -> Record xi -> a
tug = tu @(a :: Int)

foreign import data RLRecord :: RL.RowList Type -> Type

toRLRecord :: forall x xRL. ListToRow xRL x => Record x -> RLRecord xRL
toRLRecord = unsafeCoerce

ofRLRecord :: forall x xRL. ListToRow xRL x => RLRecord xRL -> Record x
ofRLRecord = unsafeCoerce

tuRL
  :: forall xn xi xo @xnRL xiRL xoRL a
   . UnionToRL xiRL xoRL xnRL
  => ListToRow xnRL xn
  => ListToRow xiRL xi
  => ListToRow xoRL xo
  => Union xn xi xo
  => Def'Default (Record xn)
  => (RLRecord xoRL -> a)
  -> RLRecord xiRL
  -> a
tuRL f ri = f (toRLRecord $ (union (defDefault @(Record xn)) $ ofRLRecord ri))

class UnionToRL xi xo xn | xi xo -> xn

tugRL
  :: forall xiRL xi a
   . ListToRow xiRL xi
  => (RLRecord (RL.Cons "a" Int xiRL) -> a)
  -> RLRecord xiRL
  -> a
tugRL = tuRL

instance UnionToRL xo xo RL.Nil
else instance
  UnionToRL xi xoTail xnTail =>
  UnionToRL xi (RL.Cons p v xoTail) (RL.Cons p v xnTail)

class UseRLRecord rowRL row | rowRL -> row where
  useRLRecord :: forall a. (Record row -> a) -> RLRecord rowRL -> a

instance
  ( UseRLRecord rowRLTail rowTail
  , ConsSymbol p v rowTail row
  ) =>
  UseRLRecord (RLCons p v rowRLTail) row where
  useRLRecord = unsafeCoerce
else instance UseRLRecord (RLRow x) x where
  useRLRecord = unsafeCoerce
else instance UseRLRecord RLNil () where
  useRLRecord = unsafeCoerce

useRLRec :: forall x. RLRecord (RLCons "a" Int (RLRow x)) -> Int
useRLRec = useRLRecord _.a

foreign import data RLCons :: forall k. Symbol -> Type -> k -> RL.RowList Type
foreign import data RLNil :: RL.RowList Type
foreign import data RLRow :: Row Type -> RL.RowList Type

domMTest :: forall dx x. MDom dx x Int
domMTest = do
  -- dom'withAdapter (xRunR @"a" 123) do
  --  ctxR'askAt @"a"
  pure 1