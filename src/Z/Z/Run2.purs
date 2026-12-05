module Z.Z.Run2
  ( Ctx
  , Ctx'Async
  , Ctx'Except
  , Future
  , Run'
  , RunA
  , RunFn
  , RunRowMw
  , RunS
  , XExtractable
  , XExtracted
  , class RunRt
  , ctx'clone
  , ctx'expand
  , ctx'expandSync
  , ctx'getAt
  , ctx'setAt
  , ctxA'adapt
  , ctxA'lift
  , ctxA'run
  , ctxA'runFrom
  , ctxE'mapAt
  , ctxE'runAt
  , ctxExc'throw
  , ctxR'askAt
  , ctxR'askBy
  , ctxR'runAt
  , ctxR'runMerged
  , ctxS'run
  , ctxS'runFrom
  ) where

import Prelude

import Control.Monad.Rec.Class (class MonadRec)
import Data.Either (Either)
import Data.Lens (Forget, view)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Foreign.Object (Object, singleton)
import Prim.Row (class Union)
import Record as Rec
import Type.Equality (class TypeEquals)
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core
  ( class ConsSymbol
  , JsError
  , T'id
  , eOr'_
  , mapL
  , obj'empty
  , rec'get
  )
import Z.Z.ThenableR2
  ( class ThenableR'RT
  , Tag'Async
  , Tag'Sync
  , ThenableR
  , thenableR'RT'isAsync
  , thenableR'ask
  , thenableR'fromSync
  , thenableR'sync
  , thenableR'try
  )

-----------------------------------------------------------

foreign import data Ctx :: Row Type -> Type

foreign import data XExtracted :: Row Type -> Type

foreign import data Ctx'Except :: Type -> Type

-----------------------------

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

-----------------------------

foreign import data Ctx'Async :: Type

type Run' rt x = ThenableR rt (Ctx x)

type RunS x = Run' Tag'Sync x

type RunA x = Run' Tag'Async x

type Future = ThenableR Tag'Async Unit

type RunRowMw xIn xOut inRes outRes appRes =
  forall rt
   . RunRt rt xIn
  => RunRt rt xOut
  => appRes (Run' rt xIn inRes -> Run' rt xOut outRes)

type RunFn x out appRes = forall rt. RunRt rt x => appRes (Run' rt x out)

ctx'expand :: forall x' @x_ x a. Union x' x_ x => RunRowMw x' x a a T'id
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

foreign import js_ctx_atSym :: forall x a. String -> Ctx x -> a

foreign import js_ctx_setAtSym
  :: forall xb xa a. String -> Ctx xb -> a -> Ctx xa

ctx'getAt :: forall @p a x' x. ConsSymbol p a x' x => Ctx x -> a
ctx'getAt = js_ctx_atSym (reflectSymbol (Proxy @p))

ctx'setAt
  :: forall @p a x' xa b xb
   . ConsSymbol p a x' xa
  => ConsSymbol p b x' xb
  => Ctx xb
  -> a
  -> Ctx xa
ctx'setAt = js_ctx_setAtSym (reflectSymbol (Proxy @p))

ctxMapAdapter :: forall x a. (Record x -> a) -> (Ctx x -> a)
ctxMapAdapter = unsafeCoerce

ctxR'askAt
  :: forall @p rt v x' x. ConsSymbol p v x' x => RunRt rt x => Run' rt x v
ctxR'askAt = ctxR'askBy (Rec.get (Proxy @p))

foreign import data CtxPartial :: Type

ctxPartialFromObj :: forall a. Object a -> CtxPartial
ctxPartialFromObj = unsafeCoerce

ctxPartialFromRec :: forall x. Record x -> CtxPartial
ctxPartialFromRec = unsafeCoerce

ctxPartialSingleton :: forall a. String -> a -> CtxPartial
ctxPartialSingleton k v = ctxPartialFromObj (singleton k v)

ctxRrunPartial
  :: forall rt x' x a
   . RunRt rt x
  => RunRt rt x'
  => CtxPartial
  -> Run' rt x a
  -> Run' rt x' a
ctxRrunPartial xPartial m = do
  ctx <- thenableR'ask
  let cLim = js_ctx_stackSize ctx
  res <- js_ctx_initReaderAt ctx xPartial m
  js_ctx_completeReaderAt cLim ctx $ pure res

ctxR'runAt
  :: forall @p rt v x' x a
   . ConsSymbol p v x' x
  => RunRt rt x
  => RunRt rt x'
  => v
  -> Run' rt x a
  -> Run' rt x' a
ctxR'runAt = ctxRrunPartial <<< ctxPartialSingleton (reflectSymbol (Proxy @p))

ctxR'runMerged
  :: forall rt xNew x' x a
   . Union xNew x' x
  => RunRt rt x
  => RunRt rt x'
  => Record xNew
  -> Run' rt x a
  -> Run' rt x' a
ctxR'runMerged = ctxRrunPartial <<< ctxPartialFromRec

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

ctxE'mapAt
  :: forall @p @e' @e rt x'' x' x a
   . ConsSymbol p (Ctx'Except e') x'' x'
  => ConsSymbol p (Ctx'Except e) x' x
  => RunRt rt x
  => RunRt rt x'
  => (e -> e')
  -> Run' rt x a
  -> Run' rt x' a
ctxE'mapAt mapErr m = do
  let symK = reflectSymbol (Proxy @p)
  let isAsync = thenableR'RT'isAsync @(ThenableR rt)
  js_ctx_mapErrorAt isAsync symK mapErr m

ctxExc'throw :: forall e a. e -> Ctx'Except e -> Effect a
ctxExc'throw = js_ctx_throw

ctxS'run :: forall a. RunS () a -> a
ctxS'run = thenableR'sync unit <<< js_ctx_provideInitial

ctxA'run :: forall a. RunA () a -> Future a
ctxA'run = js_ctx_provideInitial

ctxS'runFrom :: forall x a. XExtracted x -> RunS x a -> a
ctxS'runFrom x = thenableR'sync unit <<< js_ctx_provideInitialFrom x

ctxA'runFrom :: forall x a. XExtracted x -> RunA x a -> Future a
ctxA'runFrom = js_ctx_provideInitialFrom

ctxA'lift :: forall x a. Future a -> RunA x a
ctxA'lift = unsafeCoerce

ctxA'adapt
  :: forall x x' a. (RunS x a -> RunS x' a) -> (RunA x a -> RunA x' a)
ctxA'adapt = unsafeCoerce

foreign import js_ctx_stackSize :: forall x. Ctx x -> Int

foreign import js_ctx_initReaderAt
  :: forall rt x' x a
   . Ctx x'
  -> CtxPartial
  -> Run' rt x a
  -> Run' rt x' a

foreign import js_ctx_completeReaderAt
  :: forall rt x a
   . Int
  -> Ctx x
  -> Run' rt x a
  -> Run' rt x a

foreign import js_ctx_at :: forall x v. (Record x -> v) -> Ctx x -> v

foreign import js_ctx_mkExceptAt
  :: forall x e. Ctx x -> Ctx'Except e

foreign import js_ctx_unwrapErrorAt
  :: forall x e. String -> Ctx x -> JsError -> e

foreign import js_ctx_throwAt :: forall e x a. String -> e -> Ctx x -> a

foreign import js_ctx_mapErrorAt
  :: forall rt e' e x' x a
   . Boolean
  -> String
  -> (e' -> e)
  -> Run' rt x' a
  -> Run' rt x a

foreign import js_ctx_throw :: forall e a. e -> Ctx'Except e -> Effect a

foreign import js_ctx_provideInitial
  :: forall rt a. Run' rt () a -> ThenableR rt Unit a

foreign import js_ctx_provideInitialFrom
  :: forall x rt a. XExtracted x -> Run' rt x a -> ThenableR rt Unit a

foreign import js_ctx_clone
  :: forall x' x. XExtractable x -> Ctx x' -> XExtracted x

foreign import data XExtractable :: Row Type -> Type

ctx'clone
  :: forall rt @xc x' x
   . Union xc x' x
  => RunRt rt x
  => XExtractable xc
  -> Run' rt x (XExtracted xc)
ctx'clone cl = thenableR'ask <#> js_ctx_clone cl