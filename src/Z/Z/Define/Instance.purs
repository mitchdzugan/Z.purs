module Z.Z.Define.Instance
  ( DefL'AddAt
  , DefL'Assign
  , DefL'ClearAt
  , DefL'ConsAt
  , DefL'Delete
  , DefL'EntriesAt
  , DefL'Filter
  , DefL'HeadEntriesAt
  , DefL'HeadKeysAt
  , DefL'HeadSizeAt
  , DefL'Insert
  , DefL'InstFn
  , DefL'Lookup
  , DefL'Method
  , DefL'Property
  , DefL'PushAt
  , DefL'Self
  , DefL'SizeAt
  , DefM'AddAt
  , DefM'Assign
  , DefM'ClearAt
  , DefM'ConsAt
  , DefM'Delete
  , DefM'EntriesAt
  , DefM'Filter
  , DefM'HeadEntriesAt
  , DefM'HeadKeysAt
  , DefM'HeadSizeAt
  , DefM'Insert
  , DefM'Lookup
  , DefM'PushAt
  , DefM'SizeAt
  , DefP'Self
  , T'Method
  , T'Property
  , class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , class InstFn
  , instCall
  , instCallImpl
  , instFn
  , instGet
  , instGetImpl
  , instRWCallImpl
  , instRWGetImpl
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Z.Z.Core (arr'filter, arr'size, may'filter)
import Z.Z.Define.Core (class Define)
import Z.Z.Define.Default (class Def'Default, defDefault)
import Z.Z.Id (IdentP'Hole)
import Z.Z.It (Iterator, it'filter)
import Z.Z.Util (nth)

foreign import data DefL'Method :: Type -> Type
foreign import data DefL'Property :: Type -> Type

type T'Method m = DefL'Method m

type T'Property m = DefL'Property m

class Def'Method :: forall k. k -> Type -> Type -> Type -> Constraint
class Def'Method method value param result | method value -> param result where
  instCallImpl :: param -> value -> result

class Def'Property :: forall k. k -> Type -> Type -> Constraint
class Def'Property property value result | property value -> result where
  instGetImpl :: value -> result

class Def'RWMethod
  :: forall k1 k2. k1 -> k2 -> Type -> Type -> Type -> Constraint
class
  Def'RWMethod rw method value param result
  | method value -> rw param result where
  instRWCallImpl :: param -> value -> result

class Def'RWProperty :: forall k1 k2. k1 -> k2 -> Type -> Type -> Constraint
class
  Def'RWProperty rw property value result
  | rw property value -> result where
  instRWGetImpl :: value -> result

class InstFn :: forall k. k -> Type -> Type -> Type -> Constraint
class InstFn tag value param result | tag value -> param result where
  instFn :: param -> value -> result

instance
  Def'Method method value param result =>
  InstFn (DefL'Method method) value param result where
  instFn = instCallImpl @method @value

instance
  Def'Property property value result =>
  InstFn (DefL'Property property) value Unit result where
  instFn _ = instGetImpl @property @value

instGet
  :: forall @tag value param result
   . Def'Default param
  => InstFn tag value param result
  => value
  -> result
instGet = instFn @tag @value defDefault

instCall
  :: forall @tag value param result
   . InstFn tag value param result
  => param
  -> value
  -> result
instCall = instFn @tag @value

foreign import data DefL'InstFn :: forall k. k -> Type -> Type -> Type

instance
  InstFn tag value param result =>
  Define (DefL'InstFn tag value param) (param -> value -> result) where
  defAt = instFn @tag @value

------------------------------------------------------------------

foreign import data DefL'Filter :: Type

instance Def'Method DefL'Filter (Array v) (v -> Boolean) (Array v) where
  instCallImpl = arr'filter

instance Def'Method DefL'Filter (Iterator v) (v -> Boolean) (Iterator v) where
  instCallImpl = it'filter

instance Def'Method DefL'Filter (Maybe v) (v -> Boolean) (Maybe v) where
  instCallImpl = may'filter

type DefM'Filter = DefL'Method DefL'Filter

------------------------------------------------------------------

foreign import data DefL'AddAt :: Type

type DefM'AddAt = DefL'Method DefL'AddAt

------------------------------------------------------------------

foreign import data DefL'ConsAt :: Type

type DefM'ConsAt = DefL'Method DefL'ConsAt

------------------------------------------------------------------

foreign import data DefL'PushAt :: Type

type DefM'PushAt = DefL'Method DefL'PushAt

-----------------------------------------

foreign import data DefL'Insert :: Type

type DefM'Insert = DefL'Method DefL'Insert

-----------------------------------------

foreign import data DefL'ClearAt :: Type

type DefM'ClearAt = DefL'Method DefL'ClearAt

-----------------------------------------

foreign import data DefL'Delete :: Type

type DefM'Delete = DefL'Method DefL'Delete

-----------------------------------------

foreign import data DefL'Lookup :: Type

instance Def'Method DefL'Lookup (Array v) Int (Maybe v) where
  instCallImpl = flip nth

type DefM'Lookup = DefL'Method DefL'Lookup

-----------------------------------------

foreign import data DefL'EntriesAt :: Type

type DefM'EntriesAt = DefL'Method DefL'EntriesAt

-----------------------------------------

foreign import data DefL'HeadKeysAt :: Type

type DefM'HeadKeysAt = DefL'Method DefL'HeadKeysAt

-----------------------------------------

foreign import data DefL'HeadEntriesAt :: Type

type DefM'HeadEntriesAt = DefL'Method DefL'HeadEntriesAt

-----------------------------------------

foreign import data DefL'SizeAt :: Type

instance Def'Method DefL'SizeAt (Array v) IdentP'Hole Int where
  instCallImpl _ = arr'size

instance Def'Method DefL'SizeAt (Maybe v) IdentP'Hole Int where
  instCallImpl _ Nothing = 0
  instCallImpl _ _ = 1

type DefM'SizeAt = DefL'Method DefL'SizeAt

-----------------------------------------

foreign import data DefL'HeadSizeAt :: Type

type DefM'HeadSizeAt = DefL'Method DefL'HeadSizeAt

-----------------------------------------

foreign import data DefL'Self :: Type

type DefP'Self = DefL'Property DefL'Self

-----------------------------------------

foreign import data DefL'Assign :: Type

type DefM'Assign = DefL'Method DefL'Assign
