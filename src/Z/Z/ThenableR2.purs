module Z.Z.ThenableR2
  ( T'useStep
  , Tag'Async
  , Tag'Sync
  , ThenableR
  , ThenableRAsync
  , ThenableRSync
  , async'fromEff
  , async'fromEffPromise
  , async'run
  , async'run_
  , class ThenableR'RT
  , thenableR'RT'isAsync
  , thenableR'ask
  , thenableR'fromSync
  , thenableR'parallel
  , thenableR'runAsync
  , thenableR'sync
  , thenableR'try
  , thenableR'toAsync
  ) where

import Prelude

import Control.Monad.Rec.Class (class MonadRec, Step(..))
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Exception (Error)
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core (JsError(..))
import Z.Z.Defaultable (class Generable, GDefault, default)
import Z.Z.Promise (EffPromise)

--------------------------------

foreign import data ThenableR :: Type -> Type -> Type -> Type

foreign import data Tag'Async :: Type

foreign import data Tag'Sync :: Type

type ThenableRSync = ThenableR Tag'Sync

type ThenableRAsync = ThenableR Tag'Async

-------------------------------

instance Functor (ThenableR Tag'Async r) where
  map = js_A_thenableR_map

instance Functor (ThenableR Tag'Sync r) where
  map = js_S_thenableR_map

instance Apply (ThenableR Tag'Async r) where
  apply = js_A_thenableR_apply

instance Apply (ThenableR Tag'Sync r) where
  apply = js_S_thenableR_apply

instance Applicative (ThenableR Tag'Async r) where
  pure = js_A_thenableR_pure

instance Applicative (ThenableR Tag'Sync r) where
  pure = js_S_thenableR_pure

instance Bind (ThenableR Tag'Async r) where
  bind = js_A_thenableR_bind

instance Bind (ThenableR Tag'Sync r) where
  bind = js_S_thenableR_bind

instance
  ( Applicative (ThenableR rt r)
  , Bind (ThenableR rt r)
  ) =>
  Monad (ThenableR rt r)

instance MonadRec (ThenableR Tag'Async r) where
  tailRecM = js_A_thenableR_tailRecM useStep

instance MonadRec (ThenableR Tag'Sync r) where
  tailRecM = js_S_thenableR_tailRecM useStep

-------------------------------

class
  ThenableR'RT thenableRRt where
  thenableR'RT'isAsync :: Boolean
  thenableR'toAsync :: forall x a. thenableRRt x a -> ThenableR Tag'Async x a
  thenableR'fromSync
    :: forall x a
     . MonadRec (thenableRRt x)
    => ThenableR Tag'Sync x a
    -> thenableRRt x a

instance ThenableR'RT (ThenableR Tag'Sync) where
  thenableR'RT'isAsync = false
  thenableR'toAsync = js_S_thenableR_toA
  thenableR'fromSync = identity

instance ThenableR'RT (ThenableR Tag'Async) where
  thenableR'RT'isAsync = true
  thenableR'toAsync = identity
  thenableR'fromSync = js_S_thenableR_toA

-------------------------------

class Supplies rHas rReq where
  supply :: rHas -> rReq

instance Supplies rHas rHas where
  supply = identity
else instance (Generable rReq GDefault rReq) => Supplies rHas rReq where
  supply _ = default

-------------------------------

thenableR'sync :: forall r a. r -> ThenableR Tag'Sync r a -> a
thenableR'sync r m = f r
  where
  f :: r -> a
  f = unsafeCoerce m

thenableR'runAsync
  :: forall r a
   . r
  -> (a -> Effect Unit)
  -> (JsError -> Effect Unit)
  -> ThenableR Tag'Async r a
  -> Effect Unit
thenableR'runAsync r onD onE m =
  js_thenableR_runA r onD onE (thenableR'toAsync m)

async'run
  :: forall r a
   . Generable r GDefault r
  => (a -> Effect Unit)
  -> (JsError -> Effect Unit)
  -> ThenableR Tag'Async r a
  -> Effect Unit
async'run = thenableR'runAsync default

async'run_
  :: forall @r a
   . Generable r GDefault r
  => ThenableR Tag'Async r a
  -> Effect Unit
async'run_ = async'run (const $ pure unit) (const $ pure unit)

thenableR'ask
  :: forall thrRt r. ThenableR'RT thrRt => MonadRec (thrRt r) => thrRt r r
thenableR'ask = thenableR'fromSync js_thenableR_ask

thenableR'parallel
  :: forall thrRt r a
   . ThenableR'RT thrRt
  => MonadRec (thrRt r)
  => Array (thrRt r a)
  -> thrRt r (Array a)
thenableR'parallel = js_thenableR_parallel (thenableR'RT'isAsync @thrRt)

thenableR'try
  :: forall thrRt r a
   . ThenableR'RT thrRt
  => MonadRec (thrRt r)
  => thrRt r a
  -> thrRt r (Either JsError a)
thenableR'try = js_thenableR_try (thenableR'RT'isAsync @thrRt)
  (Left <<< JsError)
  Right

async'fromEff
  :: forall r a. Effect a -> ThenableR Tag'Async r (Either JsError a)
async'fromEff = thenableR'try <<< js_thenableR_asyncFromEff

async'fromEffPromise
  :: forall r a. EffPromise a -> ThenableR Tag'Async r (Either JsError a)
async'fromEffPromise = thenableR'try <<< js_thenableR_fromEffPromise

-------------------------------

foreign import js_thenableR_ask :: forall r. ThenableR Tag'Sync r r

type T'useStep a b =
  (a -> Effect Unit) -> (b -> Effect Unit) -> Step a b -> Effect Unit

useStep :: forall a b. T'useStep a b
useStep useLoop _ (Loop a) = useLoop a
useStep _ useDone (Done b) = useDone b

foreign import js_thenableR_sync :: forall r a. r -> ThenableR Tag'Sync r a -> a

foreign import js_thenableR_runA
  :: forall rt r a
   . r
  -> (a -> Effect Unit)
  -> (JsError -> Effect Unit)
  -> ThenableR rt r a
  -> Effect Unit

foreign import js_thenableR_asyncFromEff
  :: forall r a. Effect a -> ThenableR Tag'Async r a

js_thenableR_fromEffPromise
  :: forall r a. EffPromise a -> ThenableR Tag'Async r a
js_thenableR_fromEffPromise = unsafeCoerce

foreign import js_thenableR_parallel
  :: forall thrRt r a. Boolean -> Array (thrRt r a) -> thrRt r (Array a)

foreign import js_thenableR_try
  :: forall thrRt r a
   . Boolean
  -> (Error -> Either JsError a)
  -> (a -> Either JsError a)
  -> thrRt r a
  -> thrRt r (Either JsError a)

-------------------------------

foreign import js_S_thenableR_map
  :: forall rt r a b. (a -> b) -> (ThenableR rt r a) -> ThenableR rt r b

foreign import js_S_thenableR_apply
  :: forall rt r a b
   . ThenableR rt r (a -> b)
  -> (ThenableR rt r a)
  -> ThenableR rt r b

foreign import js_S_thenableR_pure :: forall rt r a. a -> ThenableR rt r a

foreign import js_S_thenableR_ask :: forall rt r. ThenableR rt r r

foreign import js_S_thenableR_bind
  :: forall rt r a b
   . ThenableR rt r a
  -> (a -> ThenableR rt r b)
  -> ThenableR rt r b

foreign import js_S_thenableR_tailRecM
  :: forall rt r a b
   . T'useStep a b
  -> (a -> ThenableR rt r (Step a b))
  -> a
  -> ThenableR rt r b

-------------------------------

foreign import js_A_thenableR_map
  :: forall r a b. (a -> b) -> (ThenableRAsync r a) -> ThenableRAsync r b

foreign import js_A_thenableR_apply
  :: forall r a b
   . ThenableRAsync r (a -> b)
  -> (ThenableRAsync r a)
  -> ThenableRAsync r b

foreign import js_A_thenableR_pure :: forall r a. a -> ThenableRAsync r a

foreign import js_A_thenableR_ask :: forall r. ThenableRAsync r r

foreign import js_A_thenableR_bind
  :: forall r a b
   . ThenableRAsync r a
  -> (a -> ThenableRAsync r b)
  -> ThenableRAsync r b

foreign import js_A_thenableR_tailRecM
  :: forall r a b
   . T'useStep a b
  -> (a -> ThenableRAsync r (Step a b))
  -> a
  -> ThenableRAsync r b

------------

foreign import js_S_thenableR_toA
  :: forall r a. ThenableRSync r a -> ThenableRAsync r a