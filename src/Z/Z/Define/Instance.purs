module Z.Z.Define.Instance
  ( DefL'AddAt
  , DefL'ClearAt
  , DefL'EntriesAt
  , DefL'HeadEntriesAt
  , DefL'HeadKeysAt
  , DefL'HeadSizeAt
  , DefL'Insert
  , DefL'Lookup
  , DefL'Method
  , DefL'Property
  , DefL'Remove
  , DefL'SizeAt
  , DefM'AddAt
  , DefM'ClearAt
  , DefM'EntriesAt
  , DefM'HeadEntriesAt
  , DefM'HeadKeysAt
  , DefM'HeadSizeAt
  , DefM'Insert
  , DefM'Lookup
  , DefM'Remove
  , DefM'SizeAt
  , T'Method
  , T'Property
  , class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , class InstFn
  , entries
  , entriesAt
  , headEntries
  , headEntriesAt
  , headKeys
  , headKeysAt
  , headSize
  , headSizeAt
  , instCall
  , instCallImpl
  , instFn
  , instGet
  , instGetImpl
  , instRWCallImpl
  , instRWGetImpl
  , keys
  , keysAt
  , lookup
  , lookupOr
  , lookupOr_
  , size
  , sizeAt
  , vals
  , valsAt
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Tuple (fst, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Z.Z.Core (arr'size, arr'withInd)
import Z.Z.Define.Default (class Def'Default, defDefault)
import Z.Z.Id (IdentP'Hole, _0)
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

------------------------------------------------------------------

foreign import data DefL'AddAt :: Type

type DefM'AddAt = DefL'Method DefL'AddAt

{-

xAddAt
  :: forall rt @p x param it
   . XMethod p DefM'AddAt x (param /\ it) Unit
  => (param -> it -> Run' rt x Unit)
xAddAt = curry (xCall @p @DefM'AddAt)

xAdd
  :: forall rt @p x it
   . XMethod p DefM'AddAt x (IdentP'Hole /\ it) Unit
  => (it -> Run' rt x Unit)
xAdd = xAddAt @p _0

-}

-----------------------------------------

foreign import data DefL'Insert :: Type

type DefM'Insert = DefL'Method DefL'Insert

{-

xInsert
  :: forall rt @p x k v
   . XMethod p DefM'Insert x (k /\ v) Unit
  => (k -> v -> Run' rt x Unit)
xInsert = curry (xCall @p @DefM'Insert)

-}

-----------------------------------------

foreign import data DefL'ClearAt :: Type

type DefM'ClearAt = DefL'Method DefL'ClearAt

{-

xClearAt
  :: forall rt @p x param
   . XMethod p DefM'ClearAt x param Unit
  => (param -> Run' rt x Unit)
xClearAt = xCall @p @DefM'ClearAt

xClear
  :: forall rt @p x
   . XMethod p DefM'ClearAt x IdentP'Hole Unit
  => Run' rt x Unit
xClear = xClearAt @p _0

-}

-----------------------------------------

foreign import data DefL'Remove :: Type

type DefM'Remove = DefL'Method DefL'Remove

{-

xRemove
  :: forall rt @p x k
   . XMethod p DefM'Remove x k Unit
  => (k -> Run' rt x Unit)
xRemove = xCall @p @DefM'Remove

-}

-----------------------------------------

foreign import data DefL'Lookup :: Type

instance Def'Method DefL'Lookup (Array v) Int (Maybe v) where
  instCallImpl = flip nth

type DefM'Lookup = DefL'Method DefL'Lookup

lookup
  :: forall v k res
   . Def'Method DefL'Lookup v k (Maybe res)
  => (k -> v -> Maybe res)
lookup = instCallImpl @DefL'Lookup

lookupOr_
  :: forall v k res
   . Def'Method DefL'Lookup v k (Maybe res)
  => ((Unit -> res) -> k -> v -> res)
lookupOr_ mkMissing k = lookup k <#> case _ of
  Just v -> v
  _ -> mkMissing unit

lookupOr
  :: forall v k res
   . Def'Method DefL'Lookup v k (Maybe res)
  => (res -> k -> v -> res)
lookupOr missing = lookupOr_ (const missing)

-----------------------------------------

foreign import data DefL'EntriesAt :: Type

instance Def'Method DefL'EntriesAt (Array v) IdentP'Hole (Array (Int /\ v)) where
  instCallImpl _ = arr'withInd

type DefM'EntriesAt = DefL'Method DefL'EntriesAt

entriesAt
  :: forall v param entK entV
   . Def'Method DefL'EntriesAt v param (Array (entK /\ entV))
  => (param -> v -> Array (entK /\ entV))
entriesAt = instCallImpl @DefL'EntriesAt

entries
  :: forall v entK entV
   . Def'Method DefL'EntriesAt v IdentP'Hole (Array (entK /\ entV))
  => (v -> Array (entK /\ entV))
entries = entriesAt _0

keysAt
  :: forall v param entK entV
   . Def'Method DefL'EntriesAt v param (Array (entK /\ entV))
  => (param -> v -> Array entK)
keysAt p v = fst <$> entriesAt p v

keys
  :: forall v entK entV
   . Def'Method DefL'EntriesAt v IdentP'Hole (Array (entK /\ entV))
  => (v -> Array entK)
keys = keysAt _0

valsAt
  :: forall v param entK entV
   . Def'Method DefL'EntriesAt v param (Array (entK /\ entV))
  => (param -> v -> Array entV)
valsAt p v = snd <$> entriesAt p v

vals
  :: forall v entK entV
   . Def'Method DefL'EntriesAt v IdentP'Hole (Array (entK /\ entV))
  => (v -> Array entV)
vals = valsAt _0

-----------------------------------------

foreign import data DefL'HeadKeysAt :: Type

type DefM'HeadKeysAt = DefL'Method DefL'HeadKeysAt

headKeysAt
  :: forall v param headK
   . Def'Method DefL'HeadKeysAt v param (Array headK)
  => (param -> v -> Array headK)
headKeysAt = instCallImpl @DefL'HeadKeysAt

headKeys
  :: forall v headK
   . Def'Method DefL'HeadKeysAt v IdentP'Hole (Array headK)
  => (v -> Array headK)
headKeys = headKeysAt _0

-----------------------------------------

foreign import data DefL'HeadEntriesAt :: Type

type DefM'HeadEntriesAt = DefL'Method DefL'HeadEntriesAt

headEntriesAt
  :: forall v param headK headE
   . Def'Method DefL'HeadEntriesAt v param (Array (headK /\ Array headE))
  => (param -> v -> Array (headK /\ Array headE))
headEntriesAt = instCallImpl @DefL'HeadEntriesAt

headEntries
  :: forall v headK headE
   . Def'Method DefL'HeadEntriesAt v IdentP'Hole (Array (headK /\ Array headE))
  => (v -> Array (headK /\ Array headE))
headEntries = headEntriesAt _0

-----------------------------------------

foreign import data DefL'SizeAt :: Type

instance Def'Method DefL'SizeAt (Array v) IdentP'Hole Int where
  instCallImpl _ = arr'size

type DefM'SizeAt = DefL'Method DefL'SizeAt

sizeAt
  :: forall v param
   . Def'Method DefL'SizeAt v param Int
  => (param -> v -> Int)
sizeAt = instCallImpl @DefL'SizeAt

size :: forall v. Def'Method DefL'SizeAt v IdentP'Hole Int => (v -> Int)
size = sizeAt _0

-----------------------------------------

foreign import data DefL'HeadSizeAt :: Type

type DefM'HeadSizeAt = DefL'Method DefL'HeadSizeAt

headSizeAt
  :: forall v param
   . Def'Method DefL'HeadSizeAt v param Int
  => (param -> v -> Int)
headSizeAt = instCallImpl @DefL'HeadSizeAt

headSize :: forall v. Def'Method DefL'HeadSizeAt v IdentP'Hole Int => v -> Int
headSize = headSizeAt _0
