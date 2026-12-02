module Z.Z.Define.Generic
  ( GFinTypePure
  , GFinTypeX
  , GStateAccessFull
  , GStateAccessReadOnly
  , GStateFn
  , X
  , X2d
  , X_
  , Xe
  , Xr
  , Xs
  , Xsc
  , Xw
  , add
  , addAt
  , alter
  , class CallGStateInstFn
  , class DefG'StateInstFn
  , class DefG'StateMCompleter
  , class DefG'StateMPure
  , class GStateAccessMerge
  , class GStateFinMk
  , class GStateFinTypeFromM
  , class PureGStateFn
  , clear
  , clearAt
  , cons
  , consAt
  , delete
  , entries
  , entriesAt
  , filter
  , gStateInstFn'call
  , gStateInstFn'cont
  , gStateM'complete
  , gStateM'pure
  , has
  , headEntries
  , headEntriesAt
  , headKeys
  , headKeysAt
  , headSize
  , headSizeAt
  , insert
  , keys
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
  , toPureGStateFn
  , vals
  , valsAt
  ) where

import Prelude

import Data.Maybe (Maybe, isJust)
import Data.Tuple (curry, fst, snd, uncurry)
import Data.Tuple.Nested (type (/\), (/\))
import Type.Proxy (Proxy)
import Z.Z.Core
  ( class LazyVal
  , type ($)
  , type ($->)
  , type (:&->)
  , T'id
  , lz
  , may'_
  , may'or
  )
import Z.Z.Define.Instance
  ( class InstFn
  , DefL'Method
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
  , instFn
  )
import Z.Z.Define.X.Index (class XMethod, XAt, xCall)
import Z.Z.Id (IdentP'Hole, _0)
import Z.Z.Run2 (class RunRt, Run')

foreign import data GStateAccessReadOnly :: Type

foreign import data GStateAccessFull :: Type

class GStateAccessMerge :: forall k1 k2 k3. k1 -> k2 -> k3 -> Constraint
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
  DefG'StateMCompleter gFin access a m res
  | gFin access a -> m res where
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
  DefG'StateMPure gFin a m pureA
  | gFin a -> m pureA where
  gStateM'pure :: a -> m pureA

instance
  RunRt rt x =>
  DefG'StateMPure (XAt p) a (Run' rt x) a where
  gStateM'pure = pure
else instance
  DefG'StateMPure value a ((->) value) (a /\ value) where
  gStateM'pure a value = a /\ value

-------------------------------

class DefG'StateInstFn
  :: forall k1 k2 k3 k4
   . k1
  -> k2
  -> Type
  -> (k3 -> Type)
  -> k4
  -> Type
  -> Constraint
class
  DefG'StateInstFn gFin tag param m access result
  | gFin tag -> param m access result where
  gStateInstFn'cont :: forall v. param -> (result -> m v) -> m v

type X :: forall k. k -> Type
type X = XAt

type X_ = XAt "_"
type Xe = XAt "_'x'except"
type Xw = XAt "_'x'writer"
type Xs = XAt "_'x'state"
type Xr = XAt "_'x'reader"
type Xsc = XAt "_'x'shortcircuit"
type X2d d1 d2 = XAt (d1 /\ d2)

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

class PureGStateFn :: forall k. Type -> Type -> k -> Type -> Constraint
class PureGStateFn s inRes access outRes | s inRes -> access outRes where
  toPureGStateFn :: (s -> inRes) -> s -> outRes /\ s

instance PureGStateFn s (outRes /\ s) GStateAccessFull outRes where
  toPureGStateFn = identity
else instance PureGStateFn s s GStateAccessFull Unit where
  toPureGStateFn f s = unit /\ f s
else instance PureGStateFn s outRes GStateAccessReadOnly outRes where
  toPureGStateFn f s = f s /\ s

class CallGStateInstFn
  :: forall k
   . Type
  -> k
  -> Type
  -> (Type -> Type)
  -> Type
  -> Type
  -> Type
  -> Type
  -> Constraint
class
  ( DefG'StateInstFn gFin tag param m acc instRes
  , DefG'StateMPure gFin instRes m mRes
  , DefG'StateMCompleter gFin acc mRes m res
  ) <=
  CallGStateInstFn gFin tag param m acc instRes mRes res
  | gFin tag -> param m acc instRes mRes res where
  gStateInstFn'call :: param -> m res

instance
  ( DefG'StateInstFn gFin tag param m acc instRes
  , DefG'StateMPure gFin instRes m mRes
  , DefG'StateMCompleter gFin acc mRes m res
  ) =>
  CallGStateInstFn gFin tag param m acc instRes mRes res where
  gStateInstFn'call param = gStateM'complete @gFin @acc @mRes $
    gStateInstFn'cont @gFin @tag param (gStateM'pure @gFin)

type GStateFn
  :: forall k. Type -> k -> Type -> Type -> (Type -> Type) -> Type
type GStateFn gFin tag param res useMFinalRes =
  forall m acc mRes finalRes
   . CallGStateInstFn gFin tag param m acc res mRes finalRes
  => useMFinalRes (m finalRes)

type AtHoleParam param = IdentP'Hole /\ param

--------------------------------------------------------------------------

filter
  :: forall @gFin el v
   . GStateFn gFin DefM'Filter (el -> Boolean) v $-> (el -> Boolean)
filter = gStateInstFn'call @gFin @DefM'Filter

remove
  :: forall @gFin el v
   . GStateFn gFin DefM'Filter (el -> Boolean) v $-> (el -> Boolean)
remove f = filter @gFin (not <<< f)

----------------------

addAt
  :: forall @gFin param it v
   . GStateFn gFin DefM'AddAt (param /\ it) v $ param :&-> it
addAt = curry (gStateInstFn'call @gFin @DefM'AddAt)

add :: forall @gFin it v. GStateFn gFin DefM'AddAt (AtHoleParam it) v $-> it
add = addAt @gFin _0

----------------------

consAt
  :: forall @gFin param el v
   . GStateFn gFin DefM'ConsAt (param /\ el) v $ param :&-> el
consAt = curry (gStateInstFn'call @gFin @DefM'ConsAt)

cons :: forall @gFin it v. GStateFn gFin DefM'ConsAt (AtHoleParam it) v $-> it
cons = consAt @gFin _0

----------------------

pushAt
  :: forall @gFin param el v
   . GStateFn gFin DefM'PushAt (param /\ el) v $ param :&-> el
pushAt = curry (gStateInstFn'call @gFin @DefM'PushAt)

push :: forall @gFin it v. GStateFn gFin DefM'PushAt (AtHoleParam it) v $-> it
push = pushAt @gFin _0

----------------------

insert :: forall @gFin k v. GStateFn gFin DefM'Insert (k /\ v) Unit $ k :&-> v
insert = curry (gStateInstFn'call @gFin @DefM'Insert)

----------------------

clearAt
  :: forall @gFin k. GStateFn gFin DefM'ClearAt k Unit $-> k
clearAt = gStateInstFn'call @gFin @DefM'ClearAt

clear :: forall @gFin. GStateFn gFin DefM'ClearAt IdentP'Hole Unit T'id
clear = clearAt @gFin _0

----------------------

delete :: forall @gFin k. GStateFn gFin DefM'Delete k Unit $-> k
delete = gStateInstFn'call @gFin @DefM'Delete

----------------------

lookup
  :: forall @gFinP k v gFinType gFin m acc mRes finalRes
   . GStateFinTypeFromM m gFinType
  => CallGStateInstFn gFin DefM'Lookup k m acc (Maybe v) mRes finalRes
  => GStateFinMk gFinP gFinType gFin
  => (k -> m finalRes)
lookup = gStateInstFn'call @gFin @DefM'Lookup

has
  :: forall @gFin k v acc m mRes finalRes
   . DefG'StateInstFn gFin DefM'Lookup k m acc (Maybe v)
  => DefG'StateMPure gFin Boolean m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => k
  -> m finalRes
has k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'Lookup k $ isJust >>> gStateM'pure @gFin

lookupOr
  :: forall @gFin k v acc lz m mRes finalRes
   . DefG'StateInstFn gFin DefM'Lookup k m acc (Maybe v)
  => DefG'StateMPure gFin v m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => LazyVal lz v
  => lz
  -> k
  -> m finalRes
lookupOr flback k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'Lookup k $ may'or flback >>> gStateM'pure @gFin

----------------------

entriesAt
  :: forall @gFin param entK entV
   . GStateFn gFin DefM'EntriesAt param (Array (entK /\ entV)) $-> param
entriesAt = gStateInstFn'call @gFin @DefM'EntriesAt

entries
  :: forall @gFin entK entV
   . GStateFn gFin DefM'EntriesAt IdentP'Hole (Array (entK /\ entV)) T'id
entries = entriesAt @gFin _0

keysAt
  :: forall @gFin param entK entV acc m mRes finalRes
   . DefG'StateInstFn gFin DefM'EntriesAt param m acc (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entK) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => param
  -> m finalRes
keysAt k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'EntriesAt k $ map fst >>> gStateM'pure @gFin

keys
  :: forall @gFin entK entV acc m mRes finalRes
   . DefG'StateInstFn gFin DefM'EntriesAt IdentP'Hole m acc
       (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entK) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => m finalRes
keys = keysAt @gFin _0

valsAt
  :: forall @gFin param entK entV acc m mRes finalRes
   . DefG'StateInstFn gFin DefM'EntriesAt param m acc (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entV) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => param
  -> m finalRes
valsAt k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'EntriesAt k $ map snd >>> gStateM'pure @gFin

vals
  :: forall @gFin entK entV acc m mRes finalRes
   . DefG'StateInstFn gFin DefM'EntriesAt IdentP'Hole m acc
       (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entV) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => m finalRes
vals = valsAt @gFin _0

----------------------

headEntriesAt
  :: forall @gFin param headK headE
   . GStateFn gFin DefM'HeadEntriesAt param (Array (headK /\ Array headE))
       $-> param
headEntriesAt = gStateInstFn'call @gFin @DefM'HeadEntriesAt

headEntries
  :: forall @gFin headK headE
   . GStateFn gFin DefM'HeadEntriesAt IdentP'Hole (Array (headK /\ Array headE))
       T'id
headEntries = headEntriesAt @gFin _0

----------------------

headKeysAt
  :: forall @gFin param headK
   . GStateFn gFin DefM'HeadKeysAt param (Array headK) $-> param
headKeysAt = gStateInstFn'call @gFin @DefM'HeadKeysAt

headKeys
  :: forall @gFin headK
   . GStateFn gFin DefM'HeadKeysAt IdentP'Hole (Array headK) T'id
headKeys = headKeysAt @gFin _0

----------------------

sizeAt :: forall @gFin param. GStateFn gFin DefM'SizeAt param Int $-> param
sizeAt = gStateInstFn'call @gFin @DefM'SizeAt

size :: forall @gFin. GStateFn gFin DefM'SizeAt IdentP'Hole Int T'id
size = sizeAt @gFin _0

----------------------

headSizeAt
  :: forall @gFin param. GStateFn gFin DefM'HeadSizeAt param Int $-> param
headSizeAt = gStateInstFn'call @gFin @DefM'HeadSizeAt

headSize :: forall @gFin. GStateFn gFin DefM'HeadSizeAt IdentP'Hole Int T'id
headSize = headSizeAt @gFin _0

----------------------

type T'altering gFin mkArg2 =
  forall (acc1 :: Type) (acc2 :: Type) (acc3 :: Type) k v m mRes res
   . DefG'StateInstFn gFin DefM'Lookup k m acc1 (Maybe v)
  => DefG'StateInstFn gFin DefM'Insert (k /\ v) m acc2 Unit
  => DefG'StateInstFn gFin DefM'Delete k m acc3 Unit
  => DefG'StateMPure gFin Unit m mRes
  => DefG'StateMCompleter gFin GStateAccessFull mRes m res
  => (k -> (mkArg2 v) -> m res)

type T'mkAlteringArg2'alter v = Maybe v -> Maybe v

alter :: forall @gFin. T'altering gFin T'mkAlteringArg2'alter
alter k f = gStateM'complete @gFin @GStateAccessFull do
  let mPure = gStateM'pure @gFin
  let del = gStateInstFn'cont @gFin @DefM'Delete k mPure
  let ins v = gStateInstFn'cont @gFin @DefM'Insert (k /\ v) mPure
  gStateInstFn'cont @gFin @DefM'Lookup k $ f >>> may'_ (lz \_ -> del) ins

replace :: forall @gFin. T'altering gFin T'id
replace k v = alter @gFin k $ map $ const v

type T'mkAlteringArg2'modify v = v -> v

modify :: forall @gFin. T'altering gFin T'mkAlteringArg2'modify
modify k f = alter @gFin k $ map f

----------------------------------------------

foreign import data GFinTypeX :: Type
foreign import data GFinTypePure :: Type

class GStateFinTypeFromM :: (Type -> Type) -> Type -> Constraint
class GStateFinTypeFromM m gFinType | m -> gFinType

instance GStateFinTypeFromM (Run' rt x) GFinTypeX
else instance GStateFinTypeFromM m GFinTypePure

class GStateFinMk :: forall k1. k1 -> Type -> Type -> Constraint
class GStateFinMk gFinP gFinType gFin | gFinP gFinType -> gFin

instance GStateFinMk t GFinTypePure t
instance GStateFinMk (XAt p) GFinTypeX (XAt p)
else instance GStateFinMk p GFinTypeX (XAt p)