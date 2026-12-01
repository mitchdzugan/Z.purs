module Test.Scratch where

import Node.Z.Prelude

import Debug (traceM)
import Effect.Unsafe (unsafePerformEffect)
import Z.Z.AsyncIt (asyncIt'mk, asyncIt'sink)
import Z.Z.Debug (traceMJsStr)
import Z.Z.Define.Default (defDefault)
import Z.Z.Define.Instance (addAt, headEntriesAt, insert, lookup, valsAt)
import Z.Z.Define.X.Index
  ( class XMk
  , xAdd
  , xAddAt
  , xAssign
  , xClear
  , xClearAt
  , xDelete
  , xEntries
  , xEntriesAt
  , xEval
  , xEval_
  , xExec
  , xFreeze
  , xHeadSize
  , xHeadSizeAt
  , xLookup
  , xLookupOr
  , xRun
  , xSize
  , xSizeAt
  )
import Z.Z.Eff.Dict (XDict, dict'collect)
import Z.Z.Eff.Ref (XRef, XRef'W)
import Z.Z.HashMap (hm2d'collect)
import Z.Z.Id (IdentP'Full(..), _0, identP'els)
import Z.Z.It (it'forM, it'forM_, it'maximum, it'minimum, it'range)
import Z.Z.Run2
  ( Future
  , RunS
  , ctxE'runAt
  , ctxR'askAt
  , ctxR'runAt
  , ctxS'run
  )
import Z.Z.ThenableR2
  ( async'fromEff
  , async'run
  , async'run_
  , thenableR'ask
  , thenableR'runAsync
  )

{-
runMain :: Future (Either String (Array Int))
runMain = ctxA:':run $ mapL jsErrorName <$> do
  ctxR'runAt @"hi" "hi" do
    res <- ctxE'runAt @"e" do
      traceM $ it'maximum [ 1, 2, 8, -2, 4, 5 ]
      traceM $ it'minimum [ 1, 2, 8, -2, 4, 5 ]
      names <- it'forM [ 1, 2, 3 ] \id -> do
        prefix <- ctxE'okAt @"e" =<< ctxA:':fromEff (pure "Name")
        let name = prefix <> ":[ " <> show id <> " ]"
        pure name
      traceM $ "DONE!" /\ { names }
      a1 <- ctxE'okAt @"e" =<< ctxA:':fromEff (pure 420)
      a2 <- ctxE'okAt @"e" =<< ctxA:':fromEff (pure 69)
      ctxR'runAt @"hi" 42069 do
        ctxE'failAt @"e" $ jsError' "Hello Darkness"
        hi <- ctxR'askAt @"hi"
        pure [ hi, a1, a2 ]
    currHi <- ctxR'askAt @"hi"
    traceM { currHi }
    pure res
-}

var'unwrap
  :: forall v' v l a
   . IsSymbol l
  => Cons l a v' v
  => Variant v
  -> String /\ JsAny
var'unwrap _ = reflectSymbol (Proxy @l) /\ jsAny 123

type MyVar = Variant (a :: Maybe Int, bc :: Array String)

mkMyVar :: MyVar
mkMyVar = var'inj @"a" (Just 123)

newtype WrInt = WrInt Int

traceThing :: forall m. Monad m => { a :: Int, b :: String } -> m Unit
traceThing = traceM

testRun
  :: forall x
   . RunS (r :: { b :: XRef String, c :: XDict Int String } | x) String
testRun = do
  b <- xFreeze @"r.b"
  v1 <- xLookupOr @"r.c" b 1
  v2 <- xLookupOr @"r.c" b 2
  pure $ "v1:[ " <> v1 <> " ] v2:[ " <> v2 <> " ]"

main :: Effect Unit
main = do
  let x = unit
  traceM { x }
  traceM $ encode $ [ Left 1234, Right "asdf" ]
  traceM $ encode $ 1234 /\ "asdf"
  traceM $ encode $ jsError "title" "message"
  traceM $ encode $ dec'custom "hello!"
  {-}
  thenableR'runAsync 37 (log <<< show) (log <<< show) do
    a <- do
      a1 <- thenableR'ask
      traceM { a1 }
      a2 <- pure 1 -- async'fromEff $ pure 1
      pure $ a1 + a2
    b <- pure 2
    c <- pure $ "Result is: " <> show (a + b)
    traceM { a, b, c }
    pure c
  log "before or after"
  async'run (log <<< show) (log <<< show) runMain
  -}
  traceM $ array [ 1, 2, 3 ]
  traceM $ list'collect [ 1, 2, 3 ]
  traceM $ hm2d'collect
    [ "a" /\ 1 /\ "a1"
    , "a" /\ 2 /\ "a2"
    , "a" /\ 3 /\ "a3"
    , "a" /\ 4 /\ "a4"
    , "b" /\ 2 /\ "b2"
    , "b" /\ 3 /\ "b3"
    , "b" /\ 4 /\ "b4"
    , "b" /\ 5 /\ "b5"
    , "b" /\ 6 /\ "b6"
    , "b" /\ 7 /\ "b7"
    ]
  traceM
    [ ("a" /\ 1) /\ "a1"
    , ("a" /\ 2) /\ "a2"
    , ("a" /\ 3) /\ "a3"
    ]
  traceM $ arr'concat $ map (\(a /\ ps) -> map ((/\) a) ps) $ array
    $ map array
    $ hm2d'collect
        [ "a" /\ 1 /\ "a1"
        , "a" /\ 2 /\ "a2"
        , "a" /\ 3 /\ "a3"
        , "a" /\ 4 /\ "a4"
        , "b" /\ 2 /\ "b2"
        , "b" /\ 3 /\ "b3"
        , "b" /\ 4 /\ "b4"
        , "b" /\ 5 /\ "b5"
        , "b" /\ 6 /\ "b6"
        , "b" /\ 7 /\ "b7"
        ]
  traceM $ array $ list'collect [ 1, 2, 3 ]
  traceM $ list'collect $ array $ list'collect [ 1, 2, 3 ]
  traceM $ array $ list'collect $ array $ list'collect [ 1, 2, 3 ]
  traceM $ decode @({ a :: Maybe (Maybe Int) }) $ "{ \"a\": null }"
  traceM $ decode @(Int /\ String) $ "[1234,\"asdf\"]"
  traceM $ decode @JsonDecodeError "{\"inj\":\"hello!\",\"at\":\"custom\"}"
  traceM $ jsErrorName <$> decode @JsError
    "{\"name\":\"title\",\"message\":\"message\",\"_\":\"JsError\"}"
  traceM $ decode @(Array (Either Int String)) $
    "[{\"tag\":\"Left\",\"value\":1234},{\"tag\":\"Right\",\"value\":\"asdf\"}]"
  traceM $ identP'els $ 123
  traceM $ identP'els $ 123 /\ "asf"
  traceM $ identP'els $ 123 /\ "asf" /\ true
  traceM $ identP'els $ 123 /\ "asf" /\ true /\ 1.77
  let
    d2 = dict'collect
      [ (123 /\ true /\ "oooo") /\ { name: "Oscar" }
      , (123 /\ false /\ "jjjj") /\ { name: "Josh" }
      , (125 /\ false /\ "ffff") /\ { name: "Frank" }
      ]
  traceM $ lookup (123 /\ true /\ "oooo") d2
  -- let d2d = dict'addDim d2
  -- traceM d2d
  traceM $ lookup (12 /\ true /\ "oooo") d2
  traceM "--------------------------------------"
  traceM $ map (\(s /\ { name }) -> s <> " " <> name)
    $ arr'concat
    $ map snd
    $ headEntriesAt (123 /\ _0) d2
  traceM $ valsAt _0
    $ map dict'collect
    $ dict'collect
    $ headEntriesAt (123 /\ _0) d2
  {- async iterables 
  let
    asyncIt = asyncIt'mk \{ emit, complete } -> do
      traceM "emit:[ 1 ]"
      emit 1
      traceM "emit:[ 2 ]"
      emit 2
      traceM "emit:[ 3 ]"
      emit 3
      complete
  async'run_ @Unit do
    traceM "async'run_"
    fin <- asyncIt'sink 0 asyncIt \acc a -> do
      traceM { acc, a }
      x'timeout 1000
      pure $ acc + 1
    traceM { fin }
  -- -}
  let wrInt = WrInt 1
  traceM { wrInt }
  traceM "--------------------------------------"
  traceM
    [ (+) 1 ((+) 2 ((+) 3 ((+) 4 5)))
    , (+) 1 $ (+) 2 $ (+) 3 $ (+) 4 5
    ]
  traceM $ ctxS'run do
    traceM "-"
    tmp <- xExec @"s" @(XRef'W Int) 123 do
      xAssign @"s" 111
    traceM { tmp }
    res <- xExec @"r"
      @{ b :: XRef String, c :: XDict Int String }
      { b: "xD", c: [] }
      do
        xAssign @"r.b" "=P"
        xAddAt @"r.c" _0 [ 4 /\ "d" ]
        xAssign @"r.c" $ dict'collect [ 1 /\ "a", 2 /\ "b" ]
        xDelete @"r.c" 2
        xAddAt @"r.c" _0 [ 3 /\ "c" ]
        v1 <- xLookupOr @"r.c" "MISSING" 1
        v2 <- xLookupOr @"r.c" "MISSING" 2
        v3 <- xLookupOr @"r.c" "MISSING" 3
        v4 <- xLookupOr @"r.c" "MISSING" 4
        entries <- xEntries @"r.c"
        traceM { v1, v2, v3, v4 }
        traceM { entries }
        testRun >>= traceM
    traceM $ (/\) res.c res.b
    xEval_ @"hm" @(XDict (Int /\ String /\ Boolean) String) do
      xAdd @"hm"
        [ (1 /\ "a" /\ true) /\ "1at"
        , (1 /\ "b" /\ true) /\ "1bt"
        , (1 /\ "c" /\ true) /\ "1ct"
        , (2 /\ "a" /\ true) /\ "2at"
        , (2 /\ "b" /\ true) /\ "2bt"
        , (2 /\ "c" /\ true) /\ "2ct"
        , (2 /\ "d" /\ true) /\ "2dt"
        , (1 /\ "a" /\ false) /\ "1af"
        , (1 /\ "b" /\ false) /\ "1bf"
        , (1 /\ "c" /\ false) /\ "1cf"
        , (2 /\ "a" /\ false) /\ "2af"
        , (2 /\ "b" /\ false) /\ "2bf"
        , (2 /\ "c" /\ false) /\ "2cf"
        , (2 /\ "d" /\ false) /\ "2df"
        ]
      traceM "--------------------------------------"
      xSize @"hm" >>= traceM
      xSizeAt @"hm" (1 /\ _0) >>= traceM
      xSizeAt @"hm" (1 /\ "a" /\ _0) >>= traceM
      xSizeAt @"hm" (2 /\ _0) >>= traceM
      traceM "-------------------"
      xHeadSize @"hm" >>= traceM
      xHeadSizeAt @"hm" (1 /\ _0) >>= traceM
      xHeadSizeAt @"hm" (1 /\ "a" /\ _0) >>= traceM
      xHeadSizeAt @"hm" (2 /\ _0) >>= traceM
      traceM "-------------------"
      xDelete @"hm" (1 /\ "a" /\ true)
      traceM "-------------------"
      xSize @"hm" >>= traceM
      xSizeAt @"hm" (1 /\ _0) >>= traceM
      xSizeAt @"hm" (1 /\ "a" /\ _0) >>= traceM
      xSizeAt @"hm" (2 /\ _0) >>= traceM
      traceM "-------------------"
      xHeadSize @"hm" >>= traceM
      xHeadSizeAt @"hm" (1 /\ _0) >>= traceM
      xHeadSizeAt @"hm" (1 /\ "a" /\ _0) >>= traceM
      xHeadSizeAt @"hm" (2 /\ _0) >>= traceM
      traceM "--------------------------------------"
      ctxR'askAt @"hm" <#> unwrap <#> unwrap <#> traceMJsStr <#>
        unsafePerformEffect
  traceM "-----------------------------------------------------------------"
  traceMJsStr d2
  traceM "-------------------"
  traceMJsStr $ insert (999 /\ false /\ "jjjj") { name: "Josh" } d2
  traceM "-------------------"
  traceMJsStr d2
  traceM "-------------------"
  traceMJsStr $ addAt (999 /\ false /\ _0) [ "." /\ { name: "Josh" } ] d2
  traceM $ array $ it'range 10 23
  traceM $ defDefault @(Array Int)
  traceM $ defDefault @String
  traceM $ defDefault @Unit
  traceM $ defDefault @(Maybe Number /\ String)
  traceM $ defDefault @{ a :: String, b :: Array Int }
  traceM $ defDefault @{ d :: Maybe Boolean }
  traceM $ defDefault @{ a :: String, b :: Array Int }
  traceThing $ { a: 1, b: "sdf" }