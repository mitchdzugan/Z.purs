module Z.Z.Define.X
  ( DefL'Assign
  , DefM'Assign
  , EffReader'R
  , EffReader'RW
  , EffReader'W
  , EffReader(..)
  , RWTag'R
  , RWTag'RW
  , RWTag'W
  , RWableEffReader(..)
  , Rec''XClone
  , Rec''XFreeze
  , Rec''XMk
  , XFrozen
  , XParam
  , XX
  , class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , class XClone
  , class XFreeze
  , class XInstFn
  , class XMethod
  , class XMk
  , class XProperty
  , cloneMImpl
  , freezeMImpl
  , mkMImpl
  , xAdd
  , xAddAt
  , xAlter
  , xAssign
  , xCall
  , xClear
  , xClearAt
  , xCloneImpl
  , xCons
  , xConsAt
  , xDelete
  , xEntries
  , xEntriesAt
  , xEval
  , xEval_
  , xExec
  , xExec_
  , xFreeze
  , xFreezeImpl
  , xGet
  , xHas
  , xHeadEntries
  , xHeadEntriesAt
  , xHeadKeys
  , xHeadKeysAt
  , xHeadSize
  , xHeadSizeAt
  , xInsert
  , xInstFn
  , xLookup
  , xLookupOr
  , xMkImpl
  , xModify
  , xPush
  , xPushAt
  , xReplace
  , xRun
  , xRun_
  , xSize
  , xSizeAt
  ) where

import Prelude

import Data.Lens (Forget)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol)
import Data.Tuple (curry, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Prim.Row (class Cons)
import Z.EXTERNAL.BARLOW.Barlow.Construction (class ConstructBarlow)
import Z.EXTERNAL.BARLOW.Barlow.Parser (class ParseSymbol)
import Z.Z.Core
  ( class ConsSymbol
  , class LazyVal
  , lazyVal
  , rec'get
  , unsafeRunEffM
  )
import Z.Z.Define.Default (class Def'Default, defDefault)
import Z.Z.Define.Instance
  ( class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , class InstFn
  , DefL'Method
  , DefM'AddAt
  , DefM'ClearAt
  , DefM'ConsAt
  , DefM'Delete
  , DefM'EntriesAt
  , DefM'HeadEntriesAt
  , DefM'HeadKeysAt
  , DefM'HeadSizeAt
  , DefM'Insert
  , DefM'Lookup
  , DefM'PushAt
  , DefM'SizeAt
  , instFn
  , instRWCallImpl
  , instRWGetImpl
  )
import Z.Z.Id (IdentP'Hole, _0)
import Z.Z.Row
  ( class Row2'Mk
  , class Row2'Mker
  , class RowSummon
  , class RowSummoner
  , RowSummonMap
  , RowSummonPam
  , row2'mker
  , rowSummoner
  )
import Z.Z.Run (Run', ctxR'askAt, ctxR'askAtB, ctxR'runAt)

newtype EffReader r = EffReader r

derive instance Newtype (EffReader r) _

foreign import data RWTag'R :: Type

foreign import data RWTag'RW :: Type

foreign import data RWTag'W :: Type

newtype RWableEffReader :: forall k. k -> Type -> Type
newtype RWableEffReader rw r = RW r

derive instance Newtype (RWableEffReader rw r) _

type EffReader'R v = EffReader (RWableEffReader RWTag'R v)
type EffReader'RW v = EffReader (RWableEffReader RWTag'RW v)
type EffReader'W v = EffReader (RWableEffReader RWTag'W v)

class RWTag'CanRead :: forall k. k -> Constraint
class RWTag'CanRead t

instance RWTag'CanRead RWTag'R
instance RWTag'CanRead RWTag'RW

class RWTag'CanWrite :: forall k. k -> Constraint
class RWTag'CanWrite w

instance RWTag'CanWrite RWTag'W
instance RWTag'CanWrite RWTag'RW

-------------------------------------------------------------------

class Monad m <= Def'CloneM v m | v -> m where
  cloneMImpl :: v -> m v

instance
  Def'CloneM v Effect =>
  Def'CloneM (RWableEffReader rw v) Effect where
  cloneMImpl v = wrap <$> cloneMImpl @v (unwrap v)

class XClone v where
  xCloneImpl :: v -> Effect v

foreign import data Rec''XClone :: Type

instance
  ( XClone focus
  ) =>
  Row2'Mk Rec''XClone focus Effect focus where
  row2'mk _ = xCloneImpl @focus

instance
  ( Def'CloneM v Effect
  ) =>
  XClone (EffReader v) where
  xCloneImpl v = wrap <$> cloneMImpl @v (unwrap v)
else instance
  ( Row2'Mker Rec''XClone (Record row) Effect (Record row)
  ) =>
  XClone (Record row) where
  xCloneImpl v = row2'mker @Rec''XClone @(Record row) @Effect v
else instance
  XClone v where
  xCloneImpl = pure

foreign import data Rec''XCloner :: Symbol -> Type -> Type

{-

instance
  ( XClone focus
  ) =>
  Row2'Mk Rec''XCloner (Effect focus) Identity focus where
  row2'mk _ v = Identity (xCloneImpl @focus v)

class Cloners :: Row Type -> Row Type -> Constraint
class Cloners rowIn rowOut | rowIn -> rowOut where
  cloners :: Record rowOut

instance
  Row2'Mker Rec''XCloner (Record rowOut) Identity (Record rowIn) =>
  Cloners rowIn rowOut where
  cloners = row2'mker @Rec''XCloner @(Record rowIn) @Identity

-}

-------------------------------------------------------------------

class Monad m <= Def'MkM v m param | v -> m param where
  mkMImpl :: param -> m v

instance
  Def'MkM v Effect param =>
  Def'MkM (RWableEffReader rw v) Effect param where
  mkMImpl param = wrap <$> mkMImpl @v param

class XMk v param | v -> param where
  xMkImpl :: param -> Effect v

foreign import data Rec''XMk :: Symbol -> Type -> Row Type -> Type

instance
  ( XMk focusOut focusParam
  , ConsSymbol p focusParam param' param
  , ConsSymbol p focusOut out' out
  ) =>
  RowSummon (Rec''XMk p focusOut out) focusOut { | param } Effect where
  rowSummon param = xMkImpl @focusOut $ rec'get @p param

instance
  ( Def'MkM v Effect param
  ) =>
  XMk (EffReader v) param where
  xMkImpl v = wrap <$> mkMImpl v
else instance
  ( RowSummoner (RowSummonPam row Rec''XMk) { | row } { | rowParam } Effect
  ) =>
  XMk { | row } { | rowParam } where
  xMkImpl = rowSummoner @(RowSummonPam row Rec''XMk)
else instance
  XMk v v where
  xMkImpl = pure

xEval
  :: forall rt @p x' x @v param a
   . XMk v param
  => IsSymbol p
  => Cons p v x' x
  => param
  -> Run' rt x a
  -> Run' rt x' a
xEval param m = unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @p v m

xEval_
  :: forall rt @p x' x @v param a
   . XMk v param
  => IsSymbol p
  => Cons p v x' x
  => Def'Default param
  => Run' rt x a
  -> Run' rt x' a
xEval_ = xEval @p defDefault

-------------------------------------------------------------------

class XInstFn :: forall k. k -> Type -> Type -> Type -> Constraint
class XInstFn tag value param result where
  xInstFn :: param -> value -> Effect result

instance
  InstFn tag value param (Effect result) =>
  XInstFn tag (EffReader value) param result where
  xInstFn param v = instFn @tag param $ unwrap v
else instance
  InstFn tag value param result =>
  XInstFn tag value param result where
  xInstFn param v = pure (instFn @tag param v)

-------------------------------------------------------------------

class Monad m <= Def'FreezeM v m frozen | v -> m frozen where
  freezeMImpl :: v -> m frozen

instance
  Def'FreezeM v Effect frozen =>
  Def'FreezeM (RWableEffReader rw v) Effect frozen where
  freezeMImpl = freezeMImpl <<< unwrap

class XFreeze v frozen | v -> frozen where
  xFreezeImpl :: v -> Effect frozen

foreign import data Rec''XFreeze :: Symbol -> Type -> Row Type -> Type

instance
  ( XFreeze focusV focusFrozen
  , ConsSymbol p focusV r' r
  ) =>
  RowSummon (Rec''XFreeze p focusV r) focusFrozen { | r } Effect where
  rowSummon param = xFreezeImpl @focusV $ rec'get @p param

instance
  ( Def'FreezeM v Effect frozen
  ) =>
  XFreeze (EffReader v) frozen where
  xFreezeImpl = freezeMImpl <<< unwrap
else instance
  ( RowSummoner (RowSummonMap v Rec''XFreeze) { | frozen } { | v } Effect
  ) =>
  XFreeze (Record v) (Record frozen) where
  xFreezeImpl = rowSummoner @(RowSummonMap v Rec''XFreeze)
else instance
  XFreeze v v where
  xFreezeImpl = pure

----------------------------------------------------------

instance
  Def'RWProperty rw property v result =>
  Def'Property property (RWableEffReader rw v) result where
  instGetImpl = instRWGetImpl @rw @property <<< unwrap

instance
  Def'RWMethod rw method v param result =>
  Def'Method method (RWableEffReader rw v) param result where
  instCallImpl param = instRWCallImpl @rw @method param <<< unwrap

xRun
  :: forall rt @p x' x @v param frozen a
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => XFreeze v frozen
  => param
  -> Run' rt x a
  -> Run' rt x' (a /\ frozen)
xRun param m = xEval @p param do
  a <- m
  frozen <- ctxR'askAt @p <#> unsafePerformEffect <<< xFreezeImpl @v
  pure (a /\ frozen)

xRun_
  :: forall rt @p x' x @v param frozen a
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => XFreeze v frozen
  => Def'Default param
  => Run' rt x a
  -> Run' rt x' (a /\ frozen)
xRun_ = xRun @p defDefault

xExec
  :: forall rt @p x' x @v param frozen
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => XFreeze v frozen
  => param
  -> Run' rt x Unit
  -> Run' rt x' frozen
xExec param m = xRun @p param m <#> snd

xExec_
  :: forall rt @p x' x @v param frozen
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => XFreeze v frozen
  => Def'Default param
  => Run' rt x Unit
  -> Run' rt x' frozen
xExec_ = xExec @p defDefault

-------------------------------------------------------------------
class XMethod
  :: forall k1 k2. k1 -> k2 -> Row Type -> Type -> Type -> Constraint
class XMethod p tag x param result | p tag x -> param result where
  xCall :: forall rt. param -> Run' rt x result

instance
  ( XInstFn tag value param result
  , IsSymbol p
  , ParseSymbol p plns
  , ConstructBarlow plns (Forget value) (Record x) (Record x) value value
  ) =>
  XMethod p tag x param result where
  xCall param =
    ctxR'askAtB @p @value <#> \v -> unsafePerformEffect (xInstFn @tag param v)

class XProperty
  :: forall k1 k2. k1 -> k2 -> Row Type -> Type -> Constraint
class XProperty p tag x result | p tag x -> result where
  xGet :: forall rt. Run' rt x result

instance
  ( XInstFn tag value param result
  , Def'Default param
  , IsSymbol p
  , ParseSymbol p plns
  , ConstructBarlow plns (Forget value) (Record x) (Record x) value value
  ) =>
  XProperty p tag x result where
  xGet = ctxR'askAtB @p @value <#> \v ->
    unsafePerformEffect $ xInstFn @tag (defDefault @param) v

-------------------------------------------------------------------

xFreeze
  :: forall rt @p plns x v frozen
   . IsSymbol p
  => ParseSymbol p plns
  => ConstructBarlow plns (Forget v) (Record x) (Record x) v v
  => XFreeze v frozen
  => Run' rt x frozen
xFreeze = ctxR'askAtB @p @v <#> \v -> unsafePerformEffect $ xFreezeImpl v

-----------------------------------------

foreign import data DefL'Assign :: Type

type DefM'Assign = DefL'Method DefL'Assign

xAssign
  :: forall rt @p x param
   . XMethod p DefM'Assign x param Unit
  => (param -> Run' rt x Unit)
xAssign = xCall @p @DefM'Assign

-----------------------------------------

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

-----------------------------------------

xConsAt
  :: forall rt @p x param el
   . XMethod p DefM'ConsAt x (param /\ el) Unit
  => (param -> el -> Run' rt x Unit)
xConsAt = curry (xCall @p @DefM'ConsAt)

xCons
  :: forall rt @p x el
   . XMethod p DefM'ConsAt x (IdentP'Hole /\ el) Unit
  => (el -> Run' rt x Unit)
xCons = xConsAt @p _0

-----------------------------------------

xPushAt
  :: forall rt @p x param el
   . XMethod p DefM'PushAt x (param /\ el) Unit
  => (param -> el -> Run' rt x Unit)
xPushAt = curry (xCall @p @DefM'PushAt)

xPush
  :: forall rt @p x el
   . XMethod p DefM'PushAt x (IdentP'Hole /\ el) Unit
  => (el -> Run' rt x Unit)
xPush = xPushAt @p _0

-----------------------------------------

xInsert
  :: forall rt @p x k v
   . XMethod p DefM'Insert x (k /\ v) Unit
  => (k -> v -> Run' rt x Unit)
xInsert = curry (xCall @p @DefM'Insert)

-----------------------------------------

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

-----------------------------------------

xDelete
  :: forall rt @p x k
   . XMethod p DefM'Delete x k Unit
  => (k -> Run' rt x Unit)
xDelete = xCall @p @DefM'Delete

-----------------------------------------

xLookup
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => (k -> Run' rt x (Maybe v))
xLookup = xCall @p @DefM'Lookup

xLookupOrImpl
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => ((Unit -> v) -> k -> Run' rt x v)
xLookupOrImpl mkMissing k = xLookup @p k <#> case _ of
  Just v -> v
  _ -> mkMissing unit

xLookupOr
  :: forall rt @p x k lz v
   . XMethod p DefM'Lookup x k (Maybe v)
  => LazyVal lz v
  => (lz -> k -> Run' rt x v)
xLookupOr missing = xLookupOrImpl @p (lazyVal missing)

xHas
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => (k -> Run' rt x Boolean)
xHas k = isJust <$> xLookup @p k

xAlter
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => (k -> (Maybe v -> Maybe v) -> Run' rt x Unit)
xAlter k f = xLookup @p k <#> f >>= case _ of
  Just v -> xInsert @p k v
  _ -> xDelete @p k

xReplace
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => (k -> v -> Run' rt x Unit)
xReplace k v = xAlter @p k $ map $ const v

xModify
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => (k -> (v -> v) -> Run' rt x Unit)
xModify k f = xAlter @p k $ map f

-----------------------------------------

xEntriesAt
  :: forall rt @p x param entK entV
   . XMethod p DefM'EntriesAt x param (Array (entK /\ entV))
  => (param -> Run' rt x (Array (entK /\ entV)))
xEntriesAt = xCall @p @DefM'EntriesAt

xEntries
  :: forall rt @p x entK entV
   . XMethod p DefM'EntriesAt x IdentP'Hole (Array (entK /\ entV))
  => Run' rt x (Array (entK /\ entV))
xEntries = xEntriesAt @p _0

-----------------------------------------

xHeadKeysAt
  :: forall rt @p x param headK
   . XMethod p DefM'HeadKeysAt x param (Array headK)
  => (param -> Run' rt x (Array headK))
xHeadKeysAt = xCall @p @DefM'HeadKeysAt

xHeadKeys
  :: forall rt @p x headK
   . XMethod p DefM'HeadKeysAt x IdentP'Hole (Array headK)
  => Run' rt x (Array headK)
xHeadKeys = xHeadKeysAt @p _0

-----------------------------------------

xHeadEntriesAt
  :: forall rt @p x param headK headE
   . XMethod p DefM'HeadEntriesAt x param (Array (headK /\ Array headE))
  => (param -> Run' rt x (Array (headK /\ Array headE)))
xHeadEntriesAt = xCall @p @DefM'HeadEntriesAt

xHeadEntries
  :: forall rt @p x headK headE
   . XMethod p DefM'HeadEntriesAt x IdentP'Hole (Array (headK /\ Array headE))
  => Run' rt x (Array (headK /\ Array headE))
xHeadEntries = xHeadEntriesAt @p _0

-----------------------------------------

xSizeAt
  :: forall rt @p x param
   . XMethod p DefM'SizeAt x param Int
  => (param -> Run' rt x Int)
xSizeAt = xCall @p @DefM'SizeAt

xSize
  :: forall rt @p x
   . XMethod p DefM'SizeAt x IdentP'Hole Int
  => Run' rt x Int
xSize = xSizeAt @p _0

-----------------------------------------

xHeadSizeAt
  :: forall rt @p x param
   . XMethod p DefM'HeadSizeAt x param Int
  => (param -> Run' rt x Int)
xHeadSizeAt = xCall @p @DefM'HeadSizeAt

xHeadSize
  :: forall rt @p x
   . XMethod p DefM'HeadSizeAt x IdentP'Hole Int
  => Run' rt x Int
xHeadSize = xHeadSizeAt @p _0

type XParam :: Type -> Type -> Type -> Type
type XParam param x frozen = param

type XFrozen :: Type -> Type -> Type -> Type
type XFrozen param x frozen = frozen

type XX :: Type -> Type -> Type -> Type
type XX param x frozen = x