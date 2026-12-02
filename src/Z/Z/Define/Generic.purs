module Z.Z.Define.Generic where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Tuple (fst, snd, uncurry)
import Data.Tuple.Nested (type (/\), (/\))
import Type.Proxy (Proxy)
import Z.Z.Core (lz, may'_)
import Z.Z.Define.Instance
  ( class InstFn
  , DefL'Method
  , DefM'Delete
  , DefM'Insert
  , DefM'Lookup
  , instFn
  )
import Z.Z.Define.X.Index (class XMethod, xCall)
import Z.Z.Run2 (class RunRt, Run')

foreign import data GStateAccessReadOnly :: Type

foreign import data GStateAccessFull :: Type

class GStateAccessMerge acc1 acc2 accOut | acc1 acc2 -> accOut

instance
  GStateAccessMerge GStateAccessReadOnly
    GStateAccessReadOnly
    GStateAccessReadOnly
else instance GStateAccessMerge acc1 acc2 GStateAccessFull

-------------------------------

class DefG'StateMCompleter
  :: Type -> Type -> Type -> (Type -> Type) -> Type -> Constraint
class
  DefG'StateMCompleter lastArg access a m res
  | lastArg access a -> m res where
  gStateM'complete :: m a -> m res

instance DefG'StateMCompleter (XAt p) access a (Run' rt x) a where
  gStateM'complete = identity
else instance
  DefG'StateMCompleter value GStateAccessReadOnly (a /\ value) ((->) value) a where
  gStateM'complete f v = fst (f v)
else instance
  DefG'StateMCompleter value access (Unit /\ value) ((->) value) value where
  gStateM'complete f v = snd (f v)
else instance
  DefG'StateMCompleter value access res ((->) value) res where
  gStateM'complete = ($)

-------------------------------

class DefG'StateMPure
  :: Type -> Type -> (Type -> Type) -> Type -> Constraint
class
  DefG'StateMPure lastArg a m pureA
  | lastArg a -> m pureA where
  gStateM'pure :: a -> m pureA

instance
  RunRt rt x =>
  DefG'StateMPure (XAt p) a (Run' rt x) a where
  gStateM'pure = pure
else instance
  DefG'StateMPure value a ((->) value) (a /\ value) where
  gStateM'pure a value = a /\ value

-------------------------------

class
  DefG'StateInstFn lastArg tag param m access result
  | lastArg tag -> param m access result where
  gStateInstFn'cont :: forall v. param -> (result -> m v) -> m v

newtype XAt p = XAt (Proxy p)

instance
  ( XMethod p (DefL'Method method) x param result
  , RunRt rt x
  ) =>
  DefG'StateInstFn (XAt p)
    (DefL'Method method)
    param
    (Run' rt x)
    GStateAccessFull
    result where
  gStateInstFn'cont param useResult =
    xCall @p @(DefL'Method method) param >>= useResult
else instance
  ( InstFn tag value param instResult
  , PureGStateFn value instResult access result
  ) =>
  DefG'StateInstFn value
    tag
    param
    ((->) value)
    access
    result where
  gStateInstFn'cont param useResult v =
    uncurry useResult $ toPureGStateFn (instFn @tag @value param) v

class PureGStateFn s inRes access outRes | s inRes -> access outRes where
  toPureGStateFn :: (s -> inRes) -> s -> outRes /\ s

instance PureGStateFn s (outRes /\ s) GStateAccessFull outRes where
  toPureGStateFn = identity
else instance PureGStateFn s s GStateAccessFull Unit where
  toPureGStateFn f s = unit /\ f s
else instance PureGStateFn s outRes GStateAccessReadOnly outRes where
  toPureGStateFn f s = f s /\ s

lookup
  :: forall @lastArg k v acc m mRes res
   . DefG'StateInstFn lastArg DefM'Lookup k m acc (Maybe v)
  => DefG'StateMPure lastArg (Maybe v) m mRes
  => DefG'StateMCompleter lastArg acc mRes m res
  => (k -> m res)
lookup k = gStateM'complete @lastArg @acc @mRes $
  gStateInstFn'cont @lastArg @DefM'Lookup k (gStateM'pure @lastArg)

alter
  :: forall @lastArg k v accIn1 accIn2 accIn3 accOut' accOut m mRes res
   . DefG'StateInstFn lastArg DefM'Lookup k m accIn1 (Maybe v)
  => DefG'StateInstFn lastArg DefM'Insert (k /\ v) m accIn2 Unit
  => DefG'StateInstFn lastArg DefM'Delete k m accIn3 Unit
  => GStateAccessMerge accIn1 accIn2 accOut'
  => GStateAccessMerge accOut' accIn3 accOut
  => DefG'StateMPure lastArg Unit m mRes
  => DefG'StateMCompleter lastArg accOut mRes m res
  => (k -> (Maybe v -> Maybe v) -> m res)
alter k f = gStateM'complete @lastArg @accOut @mRes do
  let mPure = gStateM'pure @lastArg
  let del = gStateInstFn'cont @lastArg @DefM'Delete k mPure
  let ins v = gStateInstFn'cont @lastArg @DefM'Insert (k /\ v) mPure
  gStateInstFn'cont @lastArg @DefM'Lookup k $ f >>> may'_ (lz \_ -> del) ins
