module Z.Z.Eff.Ref
  ( Eff'Ref
  , XRef
  , XRef'W
  , XXRef
  , eff'ref'get
  , eff'ref'new
  , eff'ref'set
  ) where

import Prelude

import Effect (Effect)
import Z.Z.Define.Effect
  ( class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , EffReader'RW
  , EffReader'W
  )
import Z.Z.Define.Instance
  ( class Def'RWMethod
  , class Def'RWProperty
  , DefL'Assign
  , DefL'Self
  )
import Z.Z.X2.Export (XXType)

foreign import data Eff'Ref :: forall k. k -> Type

foreign import js_ref_new :: forall t. t -> Effect (Eff'Ref t)
foreign import js_ref_get :: forall t. Eff'Ref t -> Effect t
foreign import js_ref_set :: forall t. Unit -> t -> Eff'Ref t -> Effect Unit

eff'ref'new :: forall @t. t -> Effect (Eff'Ref t)
eff'ref'new = js_ref_new

eff'ref'get :: forall t. Eff'Ref t -> Effect t
eff'ref'get = js_ref_get

eff'ref'set :: forall t. t -> Eff'Ref t -> Effect Unit
eff'ref'set = js_ref_set unit

instance Def'MkM (Eff'Ref t) Effect t where
  mkMImpl = js_ref_new

instance Def'FreezeM (Eff'Ref a) Effect a where
  freezeMImpl = js_ref_get

instance Def'CloneM (Eff'Ref a) Effect where
  cloneMImpl = pure

instance
  RWTag'CanWrite rw =>
  Def'RWMethod rw DefL'Assign (Eff'Ref a) a (Effect Unit) where
  instRWCallImpl = js_ref_set unit

instance
  RWTag'CanRead rw =>
  Def'RWProperty rw DefL'Self (Eff'Ref a) (Effect a) where
  instRWGetImpl = js_ref_get

type XRef (a :: Type) = EffReader'RW (Eff'Ref a)

type XRef'W (a :: Type) = EffReader'W (Eff'Ref a)

type XXRef :: Type -> XXType
type XXRef a fx = fx a (XRef a) a