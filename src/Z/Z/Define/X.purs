module Z.Z.Define.X
  ( DefL'Assign
  , DefL'Freeze
  , DefM'Assign
  , DefP'Freeze
  , EffReader'R
  , EffReader'RW
  , EffReader'W
  , EffReader(..)
  , RWTag'R
  , RWTag'RW
  , RWTag'W
  , RWableEffReader(..)
  , Rec''XFreeze
  , Rec''XMk
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , class XFreeze
  , class XInstFn
  , class XMethod
  , class XMk
  , class XProperty
  , mkMImpl
  , xAdd
  , xAddAt
  , xAssign
  , xCall
  , xClear
  , xClearAt
  , xEntries
  , xEntriesAt
  , xEval
  , xEval_
  , xExec
  , xExec_
  , xFreeze
  , xFreezeImpl
  , xGet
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
  , xLookupOr_
  , xMkImpl
  , xRemove
  , xRun
  , xRun_
  , xSize
  , xSizeAt
  ) where

import Prelude

import Data.Lens (Forget)
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol)
import Data.Tuple (curry, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Prim.Row (class Cons)
import Z.EXTERNAL.BARLOW.Barlow.Construction (class ConstructBarlow)
import Z.EXTERNAL.BARLOW.Barlow.Parser (class ParseSymbol)
import Z.Z.Core (unsafeRunEffM)
import Z.Z.Define.Default (class Def'Default, defDefault)
import Z.Z.Define.Instance
  ( class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , class InstFn
  , DefL'Method
  , DefL'Property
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
  , instFn
  , instGetImpl
  , instRWCallImpl
  , instRWGetImpl
  )
import Z.Z.Id (IdentP'Hole, _0)
import Z.Z.Row
  ( class Row'Map
  , class Row'Maper
  , class Row2'Mk
  , class Row2'Mker
  , row'maper
  , row2'mker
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

class Monad m <= Def'MkM v m param | v -> m param where
  mkMImpl :: param -> m v

class XMk v param | v -> param where
  xMkImpl :: param -> Effect v

foreign import data Rec''XMk :: Type

instance
  ( XMk focusOut focusParam
  ) =>
  Row2'Mk Rec''XMk focusOut Effect focusParam where
  row2'mk _ param = xMkImpl @focusOut @focusParam param

instance Def'MkM v Effect param => XMk (EffReader v) param where
  xMkImpl v = wrap <$> mkMImpl v
else instance
  Row2'Mker Rec''XMk (Record row) Effect (Record rowParam) =>
  XMk (Record row) (Record rowParam) where
  xMkImpl param = row2'mker @Rec''XMk @(Record row) @Effect param
else instance XMk v v where
  xMkImpl = pure

instance
  Def'MkM v Effect param =>
  Def'MkM (RWableEffReader rw v) Effect param where
  mkMImpl param = wrap <$> mkMImpl @v param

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

foreign import data DefL'Freeze :: Type

type DefP'Freeze = DefL'Property DefL'Freeze

class XFreeze v frozen | v -> frozen where
  xFreezeImpl :: v -> Effect frozen

foreign import data Rec''XFreeze :: Type

instance
  ( XFreeze focusV focusFrozen
  ) =>
  Row'Map Rec''XFreeze focusV Effect focusFrozen where
  row'map _ param = xFreezeImpl @focusV param

instance
  Def'RWProperty RWTag'R DefL'Freeze v (Effect frozen) =>
  XFreeze (EffReader (RWableEffReader rw v)) frozen where
  xFreezeImpl = instRWGetImpl @RWTag'R @DefL'Freeze @v <<< unwrap <<< unwrap
else instance
  InstFn DefP'Freeze v Unit (Effect frozen) =>
  XFreeze (EffReader v) frozen where
  xFreezeImpl = instFn @DefP'Freeze @v unit <<< unwrap
else instance
  Row'Maper Rec''XFreeze (Record v) Effect (Record frozen) =>
  XFreeze (Record v) (Record frozen) where
  xFreezeImpl param = row'maper @Rec''XFreeze @(Record v) @Effect param
else instance XFreeze v v where
  xFreezeImpl = pure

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
  :: forall rt @p x result
   . XProperty p DefP'Freeze x result
  => Run' rt x result
xFreeze = xGet @p @DefP'Freeze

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

xRemove
  :: forall rt @p x k
   . XMethod p DefM'Remove x k Unit
  => (k -> Run' rt x Unit)
xRemove = xCall @p @DefM'Remove

-----------------------------------------

xLookup
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => (k -> Run' rt x (Maybe v))
xLookup = xCall @p @DefM'Lookup

xLookupOr_
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => ((Unit -> v) -> k -> Run' rt x v)
xLookupOr_ mkMissing k = xLookup @p k <#> case _ of
  Just v -> v
  _ -> mkMissing unit

xLookupOr
  :: forall rt @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => (v -> k -> Run' rt x v)
xLookupOr missing = xLookupOr_ @p (const missing)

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