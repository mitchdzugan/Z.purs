module Z.Z.Define.Generic3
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
  , assign
  , assignPure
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
  , mapSelf
  , modify
  , over
  , over'
  , preview
  , preview'
  , push
  , pushAt
  , remove
  , replace
  , say
  , self
  , set
  , set'
  , setPure
  , setPure'
  , size
  , sizeAt
  , toArrayOf
  , toArrayOf'
  , toPureGStateFn
  , update
  , vals
  , valsAt
  , view
  , view'
  ) where

import Prelude

import Data.Lens as Lens
import Data.List (List)
import Data.Maybe (Maybe, isJust)
import Data.Monoid.Endo (Endo)
import Data.Tuple (curry, fst, snd, uncurry)
import Data.Tuple.Nested (type (/\), (/\))
import Z.Z.Barlow
  ( class ConstructBarlow'ArrGet'
  , class ConstructBarlow'Get'
  , class ConstructBarlow'MayGet'
  , class ConstructBarlow'Set'
  , First
  , barlow
  )
import Z.Z.Core
  ( class LazyVal
  , type ($)
  , type ($->)
  , type (:&->)
  , T'id
  , may'_
  , may'or
  )
import Z.Z.Define.Instance
  ( class InstFn
  , DefL'Assign
  , DefL'Method
  , DefL'Property
  , DefL'Self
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
  , instFn
  )
import Z.Z.Id (IdentP'Hole, _0)
import Z.Z.PartialRow (class PRowToRow)
import Z.Z.Run3 (class RunRt, Ctx, Run')
import Z.Z.X3.Export (class XFreeze, class XMethod, XAt, xCall, xFreeze)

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
  ( ConstructBarlow'Get' p plns (Ctx x) value
  , XFreeze value frozen
  , RunRt rt x
  ) =>
  DefG'StateInstFn (XAt p)
    (DefL'Property DefL'Self)
    Unit
    (Run' rt x)
    GStateAccessReadOnly
    frozen where
  gStateInstFn'cont _ useResult = xFreeze @p @value >>= useResult
else instance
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
  ( XMethod p (DefL'Property property) x Unit result
  , RunRt rt x
  ) =>
  DefG'StateInstFn (XAt p)
    (DefL'Property property)
    Unit
    (Run' rt x)
    GStateAccessFull
    result where
  gStateInstFn'cont _ useResult =
    xCall @p @(DefL'Property property) unit >>= useResult
else instance
  DefG'StateInstFn value
    (DefL'Property DefL'Self)
    Unit
    ((->) value)
    GStateAccessReadOnly
    value where
  gStateInstFn'cont _ useResult v = useResult v v
else instance
  DefG'StateInstFn value
    (DefL'Method DefL'Assign)
    value
    ((->) value)
    GStateAccessFull
    Unit where
  gStateInstFn'cont v useResult _ = useResult unit v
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
  :: forall k1 k2. k1 -> Type -> k2 -> Type -> Type -> (Type -> Type) -> Type
type GStateFn gFinP gFin tag param res useMFinalRes =
  forall gFinType m acc mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => CallGStateInstFn gFin tag param m acc res mRes finalRes
  => useMFinalRes (m finalRes)

type AtHoleParam param = IdentP'Hole /\ param

--------------------------------------------------------------------------

self :: forall @gFinP gFin v. GStateFn gFinP gFin DefP'Self Unit v T'id
self = gStateInstFn'call @gFin @DefP'Self unit

--------------------------------------------------------------------------

filter
  :: forall @gFinP gFin el v
   . GStateFn gFinP gFin DefM'Filter (el -> Boolean) v $-> (el -> Boolean)
filter = gStateInstFn'call @gFin @DefM'Filter

remove
  :: forall @gFinP gFin el v
   . GStateFn gFinP gFin DefM'Filter (el -> Boolean) v $-> (el -> Boolean)
remove f = filter @gFinP (not <<< f)

----------------------

addAt
  :: forall @gFinP gFin param it v
   . GStateFn gFinP gFin DefM'AddAt (param /\ it) v $ param :&-> it
addAt = curry (gStateInstFn'call @gFin @DefM'AddAt)

add
  :: forall @gFinP gFin it v
   . GStateFn gFinP gFin DefM'AddAt (AtHoleParam it) v $-> it
add = addAt @gFinP _0

----------------------

consAt
  :: forall @gFinP gFin param el v
   . GStateFn gFinP gFin DefM'ConsAt (param /\ el) v $ param :&-> el
consAt = curry (gStateInstFn'call @gFin @DefM'ConsAt)

cons
  :: forall @gFinP gFin it v
   . GStateFn gFinP gFin DefM'ConsAt (AtHoleParam it) v $-> it
cons = consAt @gFinP _0

----------------------

pushAt
  :: forall @gFinP gFin param el v
   . GStateFn gFinP gFin DefM'PushAt (param /\ el) v $ param :&-> el
pushAt = curry (gStateInstFn'call @gFin @DefM'PushAt)

push
  :: forall @gFinP gFin el v
   . GStateFn gFinP gFin DefM'PushAt (AtHoleParam el) v $-> el
push = pushAt @gFinP _0

say
  :: forall @gFinP gFin el ap v
   . Applicative ap
  => GStateFn gFinP gFin DefM'PushAt (AtHoleParam (ap el)) v $-> el
say = push @gFinP <<< pure

----------------------

insert
  :: forall @gFinP gFin k v
   . GStateFn gFinP gFin DefM'Insert (k /\ v) Unit $ k :&-> v
insert = curry (gStateInstFn'call @gFin @DefM'Insert)

----------------------

clearAt
  :: forall @gFinP gFin k. GStateFn gFinP gFin DefM'ClearAt k Unit $-> k
clearAt = gStateInstFn'call @gFin @DefM'ClearAt

clear
  :: forall @gFinP gFin. GStateFn gFinP gFin DefM'ClearAt IdentP'Hole Unit T'id
clear = clearAt @gFinP _0

----------------------

delete :: forall @gFinP gFin k. GStateFn gFinP gFin DefM'Delete k Unit $-> k
delete = gStateInstFn'call @gFin @DefM'Delete

----------------------

assign :: forall @gFinP gFin v. GStateFn gFinP gFin DefM'Assign v Unit $-> v
assign = gStateInstFn'call @gFin @DefM'Assign

assignPure
  :: forall @gFinP gFin ap v
   . Applicative ap
  => GStateFn gFinP gFin DefM'Assign (ap v) Unit $-> v
assignPure v = assign @gFinP (pure v)

----------------------

lookup
  :: forall @gFinP gFin k v. GStateFn gFinP gFin DefM'Lookup k (Maybe v) $-> k
lookup = gStateInstFn'call @gFin @DefM'Lookup

has
  :: forall @gFinP gFinType gFin k v acc m mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'Lookup k m acc (Maybe v)
  => DefG'StateMPure gFin Boolean m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => k
  -> m finalRes
has k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'Lookup k $ isJust >>> gStateM'pure @gFin

lookupOr
  :: forall @gFinP gFinType gFin k v acc lzTag @lz m mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'Lookup k m acc (Maybe v)
  => DefG'StateMPure gFin v m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => LazyVal lzTag lz v
  => lz
  -> k
  -> m finalRes
lookupOr flback k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'Lookup k $ may'or flback >>> gStateM'pure @gFin

----------------------

entriesAt
  :: forall @gFinP gFin param entK entV
   . GStateFn gFinP gFin DefM'EntriesAt param (Array (entK /\ entV)) $-> param
entriesAt = gStateInstFn'call @gFin @DefM'EntriesAt

entries
  :: forall @gFinP gFin entK entV
   . GStateFn gFinP gFin DefM'EntriesAt IdentP'Hole (Array (entK /\ entV)) T'id
entries = entriesAt @gFinP _0

keysAt
  :: forall @gFinP gFinType gFin param entK entV acc m mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'EntriesAt param m acc (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entK) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => param
  -> m finalRes
keysAt k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'EntriesAt k $ map fst >>> gStateM'pure @gFin

keys
  :: forall @gFinP gFinType gFin entK entV acc m mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'EntriesAt IdentP'Hole m acc
       (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entK) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => m finalRes
keys = keysAt @gFinP _0

valsAt
  :: forall @gFinP gFinType gFin param entK entV acc m mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'EntriesAt param m acc (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entV) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => param
  -> m finalRes
valsAt k = gStateM'complete @gFin @acc @mRes do
  gStateInstFn'cont @gFin @DefM'EntriesAt k $ map snd >>> gStateM'pure @gFin

vals
  :: forall @gFinP gFinType gFin entK entV acc m mRes finalRes
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'EntriesAt IdentP'Hole m acc
       (Array (entK /\ entV))
  => DefG'StateMPure gFin (Array entV) m mRes
  => DefG'StateMCompleter gFin acc mRes m finalRes
  => m finalRes
vals = valsAt @gFinP _0

----------------------

headEntriesAt
  :: forall @gFinP gFin param headK headE
   . GStateFn gFinP gFin DefM'HeadEntriesAt param (Array (headK /\ Array headE))
       $-> param
headEntriesAt = gStateInstFn'call @gFin @DefM'HeadEntriesAt

headEntries
  :: forall @gFinP gFin headK headE
   . GStateFn gFinP gFin DefM'HeadEntriesAt IdentP'Hole
       (Array (headK /\ Array headE))
       T'id
headEntries = headEntriesAt @gFinP _0

----------------------

headKeysAt
  :: forall @gFinP gFin param headK
   . GStateFn gFinP gFin DefM'HeadKeysAt param (Array headK) $-> param
headKeysAt = gStateInstFn'call @gFin @DefM'HeadKeysAt

headKeys
  :: forall @gFinP gFin headK
   . GStateFn gFinP gFin DefM'HeadKeysAt IdentP'Hole (Array headK) T'id
headKeys = headKeysAt @gFinP _0

----------------------

sizeAt
  :: forall @gFinP gFin param
   . GStateFn gFinP gFin DefM'SizeAt param Int $-> param
sizeAt = gStateInstFn'call @gFin @DefM'SizeAt

size :: forall @gFinP gFin. GStateFn gFinP gFin DefM'SizeAt IdentP'Hole Int T'id
size = sizeAt @gFinP _0

----------------------

headSizeAt
  :: forall @gFinP gFin param
   . GStateFn gFinP gFin DefM'HeadSizeAt param Int $-> param
headSizeAt = gStateInstFn'call @gFin @DefM'HeadSizeAt

headSize
  :: forall @gFinP gFin
   . GStateFn gFinP gFin DefM'HeadSizeAt IdentP'Hole Int T'id
headSize = headSizeAt @gFinP _0

----------------------

type T'mapSelfing
  :: forall k. k -> Type -> Type -> Type -> (Type -> Type) -> Type
type T'mapSelfing gFinP gFin vIn vOut useMFinalRes =
  forall gFinType (acc :: Type) m mRes res
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefP'Self Unit m acc vIn
  => DefG'StateMPure gFin vOut m mRes
  => DefG'StateMCompleter gFin GStateAccessReadOnly mRes m res
  => useMFinalRes (m res)

mapSelf
  :: forall @gFinP @gFin @vIn @vOut
   . T'mapSelfing gFinP gFin vIn vOut $-> (vIn -> vOut)
mapSelf f = gStateM'complete @gFin @GStateAccessReadOnly do
  gStateInstFn'cont @gFin @DefP'Self unit $ f >>> gStateM'pure @gFin

view
  :: forall @gFinP gFin vIn @vOut
   . T'mapSelfing gFinP gFin vIn vOut $-> Lens.Fold' vOut vIn vOut
view l = mapSelf @gFinP (Lens.view l)

view'
  :: forall @bSym bSymLns @gFinP gFin vIn vOut
   . ConstructBarlow'Get' bSym bSymLns vIn vOut
  => T'mapSelfing gFinP gFin vIn vOut T'id
view' = view @gFinP @vOut (barlow @bSym)

preview
  :: forall @gFinP gFin vIn @vOut
   . T'mapSelfing gFinP gFin vIn (Maybe vOut)
       $-> Lens.Fold' (First vOut) vIn vOut
preview l = mapSelf @gFinP (Lens.preview l)

preview'
  :: forall @bSym bSymLns @gFinP gFin vIn @vOut
   . ConstructBarlow'MayGet' bSym bSymLns vIn vOut
  => T'mapSelfing gFinP gFin vIn (Maybe vOut) T'id
preview' = preview @gFinP @vOut (barlow @bSym)

toArrayOf
  :: forall @gFinP gFin vIn @vOut
   . T'mapSelfing gFinP gFin vIn (Array vOut)
       $-> Lens.Fold' (Endo Function (List vOut)) vIn vOut
toArrayOf l = mapSelf @gFinP (Lens.toArrayOf l)

toArrayOf'
  :: forall @bSym bSymLns @gFinP gFin vIn @vOut
   . ConstructBarlow'ArrGet' bSym bSymLns vIn vOut
  => T'mapSelfing gFinP gFin vIn (Array vOut) T'id
toArrayOf' = toArrayOf @gFinP @vOut (barlow @bSym)

----------------------

type T'updating :: forall k. k -> Type -> Type -> (Type -> Type) -> Type
type T'updating gFinP gFin v useMFinalRes =
  forall gFinType (acc1 :: Type) (acc2 :: Type) m mRes res
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefP'Self Unit m acc1 v
  => DefG'StateInstFn gFin DefM'Assign v m acc2 Unit
  => DefG'StateMPure gFin Unit m mRes
  => DefG'StateMCompleter gFin GStateAccessFull mRes m res
  => useMFinalRes (m res)

update :: forall @gFinP gFin v. T'updating gFinP gFin v $-> (v -> v)
update f = gStateM'complete @gFin @GStateAccessFull do
  gStateInstFn'cont @gFin @DefP'Self unit $ f >>> \v ->
    gStateInstFn'cont @gFin @DefM'Assign v (gStateM'pure @gFin)

set
  :: forall @gFinP gFin @v subv
   . T'updating gFinP gFin v $ Lens.Optic' Function v subv :&-> subv
set l subv = update @gFinP (Lens.set l subv)

set'
  :: forall @bSym bSymLns @gFinP gFin @v subv
   . ConstructBarlow'Set' bSym bSymLns v subv
  => T'updating gFinP gFin v $-> subv
set' = set @gFinP @v (barlow @bSym)

setPure
  :: forall @gFinP gFin @v ap subv
   . Applicative ap
  => T'updating gFinP gFin v $ Lens.Optic' Function v (ap subv) :&-> subv
setPure l subv = update @gFinP (Lens.set l (pure subv))

setPure'
  :: forall @bSym bSymLns @gFinP gFin @v ap subv
   . Applicative ap
  => ConstructBarlow'Set' bSym bSymLns v (ap subv)
  => T'updating gFinP gFin v $-> subv
setPure' = setPure @gFinP @v (barlow @bSym)

over
  :: forall @gFinP gFin @v subv
   . T'updating gFinP gFin v $ Lens.Optic' Function v subv :&-> (subv -> subv)
over l f = update @gFinP (Lens.over l f)

over'
  :: forall @bSym bSymLns @gFinP gFin @v subv
   . ConstructBarlow'Set' bSym bSymLns v subv
  => T'updating gFinP gFin v $-> (subv -> subv)
over' = over @gFinP @v (barlow @bSym)

----------------------

type T'altering :: forall k1. k1 -> Type -> (Type -> Type) -> Type
type T'altering gFinP gFin mkArg2 =
  forall gFinType (acc1 :: Type) (acc2 :: Type) (acc3 :: Type) k v m mRes res
   . GStateFinTypeFromM m gFinType
  => GStateFinMk gFinP gFinType gFin
  => DefG'StateInstFn gFin DefM'Lookup k m acc1 (Maybe v)
  => DefG'StateInstFn gFin DefM'Insert (k /\ v) m acc2 Unit
  => DefG'StateInstFn gFin DefM'Delete k m acc3 Unit
  => DefG'StateMPure gFin Unit m mRes
  => DefG'StateMCompleter gFin GStateAccessFull mRes m res
  => (k -> mkArg2 v -> m res)

type T'mkAlteringArg2'alter v = Maybe v -> Maybe v

alter :: forall @gFinP gFin. T'altering gFinP gFin T'mkAlteringArg2'alter
alter k f = gStateM'complete @gFin @GStateAccessFull do
  let mPure = gStateM'pure @gFin
  let del = gStateInstFn'cont @gFin @DefM'Delete k mPure
  let ins v = gStateInstFn'cont @gFin @DefM'Insert (k /\ v) mPure
  gStateInstFn'cont @gFin @DefM'Lookup k $ f >>> may'_ del ins

replace :: forall @gFinP gFin. T'altering gFinP gFin T'id
replace k v = alter @gFinP k $ map $ const v

type T'idFn v = v -> v

modify :: forall @gFinP gFin. T'altering gFinP gFin T'idFn
modify k f = alter @gFinP k $ map f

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