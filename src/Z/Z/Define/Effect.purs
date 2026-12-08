module Z.Z.Define.Effect
  ( EffReader'R
  , EffReader'RW
  , EffReader'RWable
  , EffReader'W
  , EffReader(..)
  , RWTag'R
  , RWTag'RW
  , RWTag'W
  , RWableEffReader(..)
  , class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , cloneMImpl
  , freezeMImpl
  , mkMImpl
  ) where

import Prelude

import Data.Newtype (class Newtype, unwrap, wrap)
import Effect (Effect)
import Z.Z.Define.Instance
  ( class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , instRWCallImpl
  , instRWGetImpl
  )

newtype EffReader r = EffReader r

derive instance Newtype (EffReader r) _

foreign import data RWTag'R :: Type

foreign import data RWTag'RW :: Type

foreign import data RWTag'W :: Type

newtype RWableEffReader :: forall k. k -> Type -> Type
newtype RWableEffReader rw r = RW r

derive instance Newtype (RWableEffReader rw r) _

type EffReader'RWable :: forall k. k -> Type -> Type
type EffReader'RWable rw v = EffReader (RWableEffReader rw v)

type EffReader'R v = EffReader'RWable RWTag'R v
type EffReader'RW v = EffReader'RWable RWTag'RW v
type EffReader'W v = EffReader'RWable RWTag'W v

class RWTag'CanRead :: forall k. k -> Constraint
class RWTag'CanRead t

instance RWTag'CanRead RWTag'R
instance RWTag'CanRead RWTag'RW

class RWTag'CanWrite :: forall k. k -> Constraint
class RWTag'CanWrite w

instance RWTag'CanWrite RWTag'W
instance RWTag'CanWrite RWTag'RW

------------------------------------------------------------------------

instance
  Def'RWProperty rw property v result =>
  Def'Property property (RWableEffReader rw v) result where
  instGetImpl = instRWGetImpl @rw @property <<< unwrap

instance
  Def'RWMethod rw method v param result =>
  Def'Method method (RWableEffReader rw v) param result where
  instCallImpl param = instRWCallImpl @rw @method param <<< unwrap

------------------------------------------------------------------

class Monad m <= Def'FreezeM v m frozen | v -> m frozen where
  freezeMImpl :: v -> m frozen

instance
  Def'FreezeM v Effect frozen =>
  Def'FreezeM (RWableEffReader rw v) Effect frozen where
  freezeMImpl = freezeMImpl <<< unwrap

-------------------------------------------------------------------

class Monad m <= Def'CloneM v m | v -> m where
  cloneMImpl :: v -> m v

instance
  Def'CloneM v Effect =>
  Def'CloneM (RWableEffReader rw v) Effect where
  cloneMImpl v = wrap <$> cloneMImpl @v (unwrap v)

-------------------------------------------------------------------

class Monad m <= Def'MkM v m param | v -> m param where
  mkMImpl :: param -> m v

instance
  Def'MkM v Effect param =>
  Def'MkM (RWableEffReader rw v) Effect param where
  mkMImpl param = wrap <$> mkMImpl @v param