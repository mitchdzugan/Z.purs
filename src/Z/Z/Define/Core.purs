module Z.Z.Define.Core
  ( class DefType
  , class Define
  , defAt
  , defintion'uuid
  ) where

import Prelude

import Type.Proxy (Proxy(..))

class DefType :: forall k1 k2. k1 -> k2 -> Constraint
class DefType typeTag typeVal | typeTag -> typeVal

class Define :: forall k. k -> Type -> Constraint
class Define typeLabel value | typeLabel -> value where
  defAt :: value

foreign import data DefL'Singleton :: Type -> Type

type Def'Singleton :: forall k. k -> Type -> Type
type Def'Singleton typeLabel value =
  { p :: Proxy typeLabel
  , v :: value
  }

instance
  Define typeLabel value =>
  Define (DefL'Singleton typeLabel) (Def'Singleton typeLabel value) where
  defAt = { p: Proxy, v: defAt @typeLabel }

defintion'uuid :: forall @typeLabel value. Define typeLabel value => Int
defintion'uuid = js_getDefinitionId $ defAt @(DefL'Singleton typeLabel)

foreign import js_getDefinitionId
  :: forall typeLabel value. Def'Singleton typeLabel value -> Int