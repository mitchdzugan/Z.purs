module Z.Z.AsyncIt
  ( AsyncIterator
  , asyncIt'sink
  , asyncIt'mk
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Debug (traceM)
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core (T'comp)
import Z.Z.Run (Future)
import Z.Z.ThenableR (Tag'Async, ThenableR, async'run_)
import Z.Z.X.Index (x'timeout)

foreign import data AsyncIterator :: Type -> Type

foreign import data Raw'AsyncIterator :: Type -> Type

asyncIt'sink
  :: forall r acc a
   . acc
  -> AsyncIterator a
  -> (acc -> a -> ThenableR Tag'Async r acc)
  -> ThenableR Tag'Async r acc
asyncIt'sink init it handle = do
  rawIt <- pure unit <#> \_ -> unsafePerformEffect $ rawAsyncIt'start it
  traceM { rawIt }
  flip tailRecM init \acc -> do
    { value, done } <- js_rawAsyncIt_next rawIt
    if done then pure (Done acc) else Loop <$> handle acc value

asyncIt'mk
  :: forall a
   . ({ emit :: a -> Future Unit, complete :: Future Unit } -> Future Unit)
  -> AsyncIterator a
asyncIt'mk emitter = rawAsyncIt'mk do
  { emit, complete, mkIt } <- js_new_asyncIt
  async'run_ $ x'timeout 0 *> emitter { emit, complete }
  mkIt

rawAsyncIt'start :: AsyncIterator ~> T'comp Effect Raw'AsyncIterator
rawAsyncIt'start = js_rawAsyncIt_start

rawAsyncIt'mk :: T'comp Effect Raw'AsyncIterator ~> AsyncIterator
rawAsyncIt'mk = unsafeCoerce

foreign import js_rawAsyncIt_next
  :: forall r a
   . Raw'AsyncIterator a
  -> ThenableR Tag'Async r { value :: a, done :: Boolean }

foreign import js_new_asyncIt
  :: forall a
   . Effect
       { emit :: a -> Future Unit
       , complete :: Future Unit
       , mkIt :: Effect (Raw'AsyncIterator a)
       }

foreign import js_rawAsyncIt_start
  :: AsyncIterator ~> T'comp Effect Raw'AsyncIterator