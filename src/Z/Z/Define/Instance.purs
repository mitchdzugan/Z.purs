module Z.Z.Define.Instance
  ( DefL'AddAt
  , DefL'ClearAt
  , DefL'ConsAt
  , DefL'Delete
  , DefL'EntriesAt
  , DefL'Filter
  , DefL'HeadEntriesAt
  , DefL'HeadKeysAt
  , DefL'HeadSizeAt
  , DefL'Insert
  , DefL'Lookup
  , DefL'Method
  , DefL'Property
  , DefL'PushAt
  , DefL'SizeAt
  , DefL'Throw
  , DefM'AddAt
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
  , DefM'Throw
  , T'Method
  , T'Property
  , add
  , addAt
  , alter
  , class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , class InstFn
  , clear
  , clearAt
  , cons
  , consAt
  , delete
  , entriesAt
  , filter
  , has
  , headEntries
  , headEntriesAt
  , headKeys
  , headKeysAt
  , headSize
  , headSizeAt
  , insert
  , instCall
  , instCallImpl
  , instFn
  , instGet
  , instGetImpl
  , instRWCallImpl
  , instRWGetImpl
  , keysAt
  , lookup
  , lookupOr
  , modify
  , push
  , pushAt
  , remove
  , replace
  , size
  , sizeAt
  , throw
  , valsAt
  ) where

import Prelude

import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (curry, fst, snd)
import Data.Tuple.Nested (type (/\))
import Z.Z.Core (class LazyVal, arr'filter, arr'size, lazyVal, may'filter)
import Z.Z.Define.Default (class Def'Default, defDefault)
import Z.Z.Id (IdentP'Hole, _0)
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

------------------------------------------------------------------

foreign import data DefL'Filter :: Type

instance Def'Method DefL'Filter (Array v) (v -> Boolean) (Array v) where
  instCallImpl = arr'filter

instance Def'Method DefL'Filter (Iterator v) (v -> Boolean) (Iterator v) where
  instCallImpl = it'filter

instance Def'Method DefL'Filter (Maybe v) (v -> Boolean) (Maybe v) where
  instCallImpl = may'filter

type DefM'Filter = DefL'Method DefL'Filter

filter
  :: forall v el
   . Def'Method DefL'Filter v (el -> Boolean) v
  => ((el -> Boolean) -> v -> v)
filter = instCallImpl @DefL'Filter

remove
  :: forall v el
   . Def'Method DefL'Filter v (el -> Boolean) v
  => ((el -> Boolean) -> v -> v)
remove f = filter (not <<< f)

------------------------------------------------------------------

type AtHoleParam param = IdentP'Hole /\ param

------------------------------------------------------------------

foreign import data DefL'AddAt :: Type

type DefM'AddAt = DefL'Method DefL'AddAt

addAt
  :: forall v param it
   . Def'Method DefL'AddAt v (param /\ it) v
  => (param -> it -> v -> v)
addAt = curry (instCallImpl @DefL'AddAt)

add :: forall v it. Def'Method DefL'AddAt v (AtHoleParam it) v => it -> v -> v
add = addAt _0

------------------------------------------------------------------

foreign import data DefL'ConsAt :: Type

type DefM'ConsAt = DefL'Method DefL'ConsAt

consAt
  :: forall v param a
   . Def'Method DefL'ConsAt v (param /\ a) v
  => (param -> a -> v -> v)
consAt = curry (instCallImpl @DefL'ConsAt)

cons :: forall v a. Def'Method DefL'ConsAt v (AtHoleParam a) v => a -> v -> v
cons = consAt _0

------------------------------------------------------------------

foreign import data DefL'PushAt :: Type

type DefM'PushAt = DefL'Method DefL'PushAt

pushAt
  :: forall v param a
   . Def'Method DefL'PushAt v (param /\ a) v
  => (param -> a -> v -> v)
pushAt = curry (instCallImpl @DefL'PushAt)

push :: forall v a. Def'Method DefL'PushAt v (AtHoleParam a) v => a -> v -> v
push = pushAt _0

-----------------------------------------

foreign import data DefL'Insert :: Type

type DefM'Insert = DefL'Method DefL'Insert

insert
  :: forall v vk vv
   . Def'Method DefL'Insert v (vk /\ vv) v
  => (vk -> vv -> v -> v)
insert = curry (instCallImpl @DefL'Insert)

-----------------------------------------

foreign import data DefL'ClearAt :: Type

type DefM'ClearAt = DefL'Method DefL'ClearAt

clearAt
  :: forall v param
   . Def'Method DefL'ClearAt v param v
  => (param -> v -> v)
clearAt = instCallImpl @DefL'ClearAt

clear :: forall v. Def'Method DefL'ClearAt v IdentP'Hole v => v -> v
clear = clearAt _0

-----------------------------------------

foreign import data DefL'Delete :: Type

type DefM'Delete = DefL'Method DefL'Delete

delete :: forall v k. Def'Method DefL'Delete v k v => k -> v -> v
delete = instCallImpl @DefL'Delete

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

lookupOrImpl
  :: forall v k res
   . Def'Method DefL'Lookup v k (Maybe res)
  => ((Unit -> res) -> k -> v -> res)
lookupOrImpl mkMissing k = lookup k <#> case _ of
  Just v -> v
  _ -> mkMissing unit

lookupOr
  :: forall v k lz res
   . Def'Method DefL'Lookup v k (Maybe res)
  => LazyVal lz res
  => (lz -> k -> v -> res)
lookupOr missing = lookupOrImpl (lazyVal missing)

has
  :: forall v k res
   . Def'Method DefL'Lookup v k (Maybe res)
  => (k -> v -> Boolean)
has k v = isJust $ lookup k v

alter
  :: forall t k v
   . Def'Method DefL'Lookup t k (Maybe v)
  => Def'Method DefL'Insert t (k /\ v) t
  => Def'Method DefL'Delete t k t
  => (k -> (Maybe v -> Maybe v) -> t -> t)
alter k f t = case lookup k t # f of
  Just v -> insert k v t
  _ -> delete k t

replace
  :: forall t k v
   . Def'Method DefL'Lookup t k (Maybe v)
  => Def'Method DefL'Insert t (k /\ v) t
  => Def'Method DefL'Delete t k t
  => (k -> v -> t -> t)
replace k v = alter k $ map $ const v

modify
  :: forall t k v
   . Def'Method DefL'Lookup t k (Maybe v)
  => Def'Method DefL'Insert t (k /\ v) t
  => Def'Method DefL'Delete t k t
  => (k -> (v -> v) -> t -> t)
modify k f = alter k $ map f

-----------------------------------------

foreign import data DefL'EntriesAt :: Type

type DefM'EntriesAt = DefL'Method DefL'EntriesAt

entriesAt
  :: forall v param entK entV
   . Def'Method DefL'EntriesAt v param (Array (entK /\ entV))
  => (param -> v -> Array (entK /\ entV))
entriesAt = instCallImpl @DefL'EntriesAt

keysAt
  :: forall v param entK entV
   . Def'Method DefL'EntriesAt v param (Array (entK /\ entV))
  => (param -> v -> Array entK)
keysAt p v = fst <$> entriesAt p v

valsAt
  :: forall v param entK entV
   . Def'Method DefL'EntriesAt v param (Array (entK /\ entV))
  => (param -> v -> Array entV)
valsAt p v = snd <$> entriesAt p v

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

instance Def'Method DefL'SizeAt (Maybe v) IdentP'Hole Int where
  instCallImpl _ Nothing = 0
  instCallImpl _ _ = 1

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

-----------------------------------------

foreign import data DefL'Throw :: Type

type DefM'Throw = DefL'Method DefL'Throw

throw :: forall v e a. Def'Method DefL'Throw v e a => (e -> v -> a)
throw = instCallImpl @DefL'Throw