module Z.Z.Run2
  ( Ctx
  , Ctx'Async
  , Ctx'Except
  , Ctx'Extract
  , Future
  , Run'
  , RunA
  , RunG
  , RunG1
  , RunJoin
  , RunS
  , RunRowFn
  , class RunRt
  , ctx'clone
  , ctx'expand
  , ctx'expandSync
  , ctxA'adapt
  , ctxA'lift
  , ctxA'run
  , ctxA'runFrom
  , ctxE'failAt
  , ctxE'okAt
  , ctxE'runAt
  , ctxE'throwAt
  , ctxR'askAt
  , ctxR'askAtB
  , ctxR'askBy
  , ctxR'runAt
  , ctxS'run
  , ctxS'runFrom
  , type (*->)
  , type (@*->)
  , type (@->)
  , type (@.->)
  , type (@^->)
  ) where

import Prelude

import Control.Monad.Rec.Class (class MonadRec)
import Data.Either (Either)
import Data.Lens (Forget, view)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Foreign.Object (Object)
import Prim.Row (class Union)
import Record as Rec
import Type.Equality (class TypeEquals)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Barlow
  ( class ConstructBarlow
  , class ConstructBarlow'Get'
  , class ParseSymbol
  , barlow
  )
import Z.Z.Core (class ConsSymbol, JsError, eOr'_, mapL, obj'empty, rec'get)
import Z.Z.ThenableR2
  ( class ThenableR'RT
  , Tag'Async
  , Tag'Sync
  , ThenableR
  , thenableR'ask
  , thenableR'fromSync
  , thenableR'sync
  , thenableR'try
  )

-----------------------------------------------------------

foreign import data Ctx :: Row Type -> Type

foreign import data Ctx'Extract :: Row Type -> Type

foreign import data Ctx'Except :: Type -> Type

foreign import data Ctx'Async :: Type

type Run' rt x = ThenableR rt (Ctx x)

type RunS x = Run' Tag'Sync x

type RunA x = Run' Tag'Async x

-- type RunG x a thrRt = thrRt (Ctx x) a

-- type RunG1 x a = forall thrRt. ThenableR'RT thrRt => thrRt (Ctx x) a

type RunG x a rt = Run' rt x a

type RunG1 x a = forall rt. RunRt rt x => Run' rt x a

type RunJoin f1 f2 = forall rt x. RunRt rt x => f1 rt -> f2 rt

type Future = ThenableR Tag'Async Unit

infixl 3 type RunG as @->
infixl 3 type RunG1 as @*->
infixl 3 type RunS as @.->
infixl 3 type RunA as @^->
infixl 2 type RunJoin as *->

type RunRowFn xIn xOut inRes outRes =
  forall rt
   . RunRt rt xIn
  => RunRt rt xOut
  => Run' rt xIn inRes
  -> Run' rt xOut outRes

class
  ( ThenableR'RT (ThenableR rt)
  , MonadRec (ThenableR rt (Ctx x))
  ) <=
  RunRt rt x

instance
  ( ThenableR'RT (ThenableR rt)
  , MonadRec (ThenableR rt (Ctx x))
  ) =>
  RunRt rt x

ctx'expand
  :: forall x' @x_ x a. Union x' x_ x => x' @-> a *-> x @-> a
ctx'expand = unsafeCoerce

ctx'expandSync
  :: forall x' @x_ x a @rt
   . RunRt rt x
  => Union x' x_ x
  => RunS x' a
  -> Run' rt x a
ctx'expandSync = thenableR'fromSync <<< ctx'expand

ctxR'askBy :: forall rt x v. RunRt rt x => (Record x -> v) -> Run' rt x v
ctxR'askBy f = thenableR'ask <#> js_ctx_at f

ctxR'askAt
  :: forall @p rt v x' x. ConsSymbol p v x' x => RunRt rt x => Run' rt x v
ctxR'askAt = ctxR'askBy (Rec.get (Proxy @p))

ctxR'askAtB
  :: forall @p plns rt @v x
   . IsSymbol p
  => ParseSymbol p plns
  => ConstructBarlow plns (Forget v) (Record x) (Record x) v v
  => RunRt rt x
  => Run' rt x v
ctxR'askAtB = ctxR'askBy (view (barlow @p))

ctxR'runAt
  :: forall @p rt v x' x a
   . ConsSymbol p v x' x
  => RunRt rt x
  => RunRt rt x'
  => v
  -> Run' rt x a
  -> Run' rt x' a
ctxR'runAt v m = do
  let k = reflectSymbol (Proxy @p)
  ctx <- thenableR'ask
  res <- js_ctx_initReaderAt ctx k v m
  js_ctx_completeReaderAt ctx k $ pure res

ctxE'runAt
  :: forall @p @e rt x' x a
   . ConsSymbol p (Ctx'Except e) x' x
  => RunRt rt x
  => RunRt rt x'
  => Run' rt x a
  -> Run' rt x' (Either e a)
ctxE'runAt m = do
  let symK = reflectSymbol (Proxy @p)
  exc <- thenableR'ask <#> js_ctx_mkExceptAt
  ctxR'runAt @p exc do
    r <- thenableR'ask
    mapL (js_ctx_unwrapErrorAt symK r) <$> thenableR'try m

ctxE'throwAt
  :: forall @p e rt x' x a
   . ConsSymbol p (Ctx'Except e) x' x
  => RunRt rt x
  => e
  -> Run' rt x a
ctxE'throwAt e = thenableR'ask <#> js_ctx_throwAt (reflectSymbol (Proxy @p)) e

ctxE'failAt
  :: forall @p e rt x' x
   . ConsSymbol p (Ctx'Except e) x' x
  => RunRt rt x
  => e
  -> Run' rt x Unit
ctxE'failAt = ctxE'throwAt @p

ctxE'okAt
  :: forall @p e rt x' x a
   . ConsSymbol p (Ctx'Except e) x' x
  => RunRt rt x
  => Either e a
  -> Run' rt x a
ctxE'okAt = eOr'_ (ctxE'throwAt @p) pure

ctxS'run :: forall a. RunS () a -> a
ctxS'run = thenableR'sync unit <<< js_ctx_provideInitial

ctxA'run :: forall a. RunA () a -> Future a
ctxA'run = js_ctx_provideInitial

ctxS'runFrom :: forall x a. Ctx'Extract x -> RunS x a -> a
ctxS'runFrom x = thenableR'sync unit <<< js_ctx_provideInitialFrom x

ctxA'runFrom :: forall x a. Ctx'Extract x -> RunA x a -> Future a
ctxA'runFrom = js_ctx_provideInitialFrom

ctxA'lift :: forall x a. Future a -> RunA x a
ctxA'lift = unsafeCoerce

ctxA'adapt
  :: forall x x' a. (RunS x a -> RunS x' a) -> (RunA x a -> RunA x' a)
ctxA'adapt = unsafeCoerce

foreign import js_ctx_initReaderAt
  :: forall rt v x' x a
   . Ctx x'
  -> String
  -> v
  -> Run' rt x a
  -> Run' rt x' a

foreign import js_ctx_completeReaderAt
  :: forall rt x a
   . Ctx x
  -> String
  -> Run' rt x a
  -> Run' rt x a

foreign import js_ctx_at :: forall x v. (Record x -> v) -> Ctx x -> v

foreign import js_ctx_mkExceptAt
  :: forall x e. Ctx x -> Ctx'Except e

foreign import js_ctx_unwrapErrorAt
  :: forall x e. String -> Ctx x -> JsError -> e

foreign import js_ctx_throwAt :: forall e x a. String -> e -> Ctx x -> a

foreign import js_ctx_provideInitial
  :: forall rt a. Run' rt () a -> ThenableR rt Unit a

foreign import js_ctx_provideInitialFrom
  :: forall x rt a. Ctx'Extract x -> Run' rt x a -> ThenableR rt Unit a

foreign import js_ctx_clone
  :: forall x'' x' x. Record x'' -> Ctx x' -> Ctx'Extract x

ctx'clone :: forall @x x'. Ctx x' -> Ctx'Extract x
ctx'clone = js_ctx_clone {}