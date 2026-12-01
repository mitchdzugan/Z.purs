module Z.Z.Define.X.Index
  ( DefL'Assign
  , DefM'Assign
  , EffReader'R
  , EffReader'RW
  , EffReader'RWable
  , EffReader'W
  , EffReader(..)
  , RWTag'R
  , RWTag'RW
  , RWTag'W
  , RWableEffReader(..)
  , Rec''XClone
  , Rec''XFreeze
  , Rec''XMk
  , T'useDefault
  , T'xAlter
  , T'xCons
  , T'xConsAt
  , T'xConsIt
  , T'xEval
  , T'xExec
  , T'xFreeze
  , T'xInsert
  , T'xLookup
  , T'xModify
  , T'xRun
  , T'xView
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
  , xConsIt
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
  , xOk
  , xPush
  , xPushAt
  , xReplace
  , xRun
  , xRun_
  , xSize
  , xSizeAt
  , xThrow
  , xThrow_
  , xTry
  , xView
  ) where

import Prelude

import Data.Either (Either)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol)
import Data.Tuple (snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Prim.Row (class Cons)
import Z.Z.Barlow (class ConstructBarlow'Get')
import Z.Z.Core
  ( class ConsSymbol
  , class LazyVal
  , eOr'_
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
  , DefM'Throw
  , instFn
  , instRWCallImpl
  , instRWGetImpl
  )
import Z.Z.Id (IdentP'Hole, _0)
import Z.Z.It (class Iterable, forM_)
import Z.Z.Row
  ( class RowHandler
  , class RowMRecordMap
  , class RowMRecordMapTo
  , rowRec
  )
import Z.Z.Run2
  ( type (@*->)
  , Ctx'Except
  , RunRowFn
  , ctxE'runAt
  , ctxR'askAt
  , ctxR'askAtB
  , ctxR'runAt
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

-------------------------------------------------------------------

class Monad m <= Def'CloneM v m | v -> m where
  cloneMImpl :: v -> m v

instance
  Def'CloneM v Effect =>
  Def'CloneM (RWableEffReader rw v) Effect where
  cloneMImpl v = wrap <$> cloneMImpl @v (unwrap v)

class XClone v where
  xCloneImpl :: v -> Effect v

foreign import data Rec''XClone :: Symbol -> Type -> Row Type -> Type

instance
  ( XClone focus
  , ConsSymbol p focus param' param
  ) =>
  RowHandler (Rec''XClone p focus param) { | param } (Effect focus) where
  handleRow param = xCloneImpl @focus $ rec'get @p param

instance
  ( Def'CloneM v Effect
  ) =>
  XClone (EffReader v) where
  xCloneImpl v = wrap <$> cloneMImpl @v (unwrap v)
else instance
  ( RowMRecordMap Rec''XClone vRow vRowList { | vRow } Effect vRow vRowList
  ) =>
  XClone (Record vRow) where
  xCloneImpl = rowRec @Rec''XClone @vRow
else instance
  XClone v where
  xCloneImpl = pure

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
  RowHandler (Rec''XMk p focusOut out) { | param } (Effect focusOut) where
  handleRow param = xMkImpl @focusOut $ rec'get @p param

instance
  ( Def'MkM v Effect param
  ) =>
  XMk (EffReader v) param where
  xMkImpl v = wrap <$> mkMImpl v
else instance
  ( RowMRecordMapTo Rec''XMk pRow pRowList Record paramRow paramRowList Effect
  ) =>
  XMk { | pRow } { | paramRow } where
  xMkImpl = rowRec @Rec''XMk @pRow
else instance
  XMk v v where
  xMkImpl = pure

type T'xEval finT v p =
  forall x' x param a
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => finT param (RunRowFn x x' a a)

xEval :: forall @p @v. T'xEval (->) v p
xEval param m = unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @p v m

xEval_ :: forall @p @v. T'xEval T'useDefault v p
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
  InstFn tag (Ctx'Except e) param (Effect result) =>
  XInstFn tag (Ctx'Except e) param result where
  xInstFn = instFn @tag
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
  RowHandler (Rec''XFreeze p focusV r) { | r } (Effect focusFrozen) where
  handleRow param = xFreezeImpl @focusV $ rec'get @p param

instance
  ( Def'FreezeM v Effect frozen
  ) =>
  XFreeze (EffReader v) frozen where
  xFreezeImpl = freezeMImpl <<< unwrap
else instance
  ( RowMRecordMap Rec''XFreeze vRow vRowList { | vRow } Effect resRow resRowList
  ) =>
  XFreeze (Record vRow) (Record resRow) where
  xFreezeImpl = rowRec @Rec''XFreeze @vRow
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

type T'useDefault param res = Def'Default param => res

-------

type T'xRun finT v p =
  forall x' x param frozen a
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => XFreeze v frozen
  => finT param (RunRowFn x x' a (a /\ frozen))

xRun :: forall @p @v. T'xRun (->) v p
xRun param m = xEval @p param do
  a <- m
  frozen <- ctxR'askAt @p <#> unsafePerformEffect <<< xFreezeImpl @v
  pure (a /\ frozen)

xRun_ :: forall @p @v. T'xRun T'useDefault v p
xRun_ = xRun @p defDefault

-------

type T'xExec finT v p =
  forall x' x param frozen
   . IsSymbol p
  => Cons p v x' x
  => XMk v param
  => XFreeze v frozen
  => finT param (RunRowFn x x' Unit frozen)

xExec :: forall @p @v. T'xExec (->) v p
xExec param m = xRun @p param m <#> snd

xExec_ :: forall @p @v. T'xExec T'useDefault v p
xExec_ = xExec @p defDefault

-------------------------------------------------------------------
class XMethod
  :: forall k1 k2. k1 -> k2 -> Row Type -> Type -> Type -> Constraint
class XMethod p tag x param result | p tag x -> param result where
  xCall :: param -> x @*-> result

instance
  ( XInstFn tag value param result
  , ConstructBarlow'Get' p plns (Record x) value
  ) =>
  XMethod p tag x param result where
  xCall param =
    ctxR'askAtB @p @value <#> \v -> unsafePerformEffect (xInstFn @tag param v)

class XProperty
  :: forall k1 k2. k1 -> k2 -> Row Type -> Type -> Constraint
class XProperty p tag x result | p tag x -> result where
  xGet :: x @*-> result

instance
  ( XInstFn tag value param result
  , Def'Default param
  , ConstructBarlow'Get' p plns (Record x) value
  ) =>
  XProperty p tag x result where
  xGet = ctxR'askAtB @p @value <#> \v ->
    unsafePerformEffect $ xInstFn @tag (defDefault @param) v

-------------------------------------------------------------------

type T'xFreeze v p =
  forall plns x frozen
   . ConstructBarlow'Get' p plns (Record x) v
  => XFreeze v frozen
  => x @*-> frozen

xFreeze :: forall @p @v. T'xFreeze v p
xFreeze = ctxR'askAtB @p @v <#> \v -> unsafePerformEffect $ xFreezeImpl v

-----------------------------------------

type T'xView v p =
  forall plns x frozen
   . ConstructBarlow'Get' p plns (Record x) v
  => XFreeze v frozen
  => x @*-> frozen

xView :: forall @p @v. T'xView v p
xView = ctxR'askAtB @p @v <#> \v -> unsafePerformEffect $ xFreezeImpl v

-----------------------------------------

foreign import data DefL'Assign :: Type

type DefM'Assign = DefL'Method DefL'Assign

xAssign
  :: forall @p x param
   . XMethod p DefM'Assign x param Unit
  => (param -> x @*-> Unit)
xAssign = xCall @p @DefM'Assign

-----------------------------------------

xAddAt
  :: forall @p x param it
   . XMethod p DefM'AddAt x (param /\ it) Unit
  => (param -> it -> x @*-> Unit)
xAddAt param it = xCall @p @DefM'AddAt (param /\ it)

xAdd
  :: forall @p x it
   . XMethod p DefM'AddAt x (IdentP'Hole /\ it) Unit
  => (it -> x @*-> Unit)
xAdd = xAddAt @p _0

-----------------------------------------

type T'xConsAt :: forall k. k -> Type
type T'xConsAt p =
  forall x param el
   . XMethod p DefM'ConsAt x (param /\ el) Unit
  => (param -> el -> x @*-> Unit)

xConsAt :: forall @p. T'xConsAt p
xConsAt p el = xCall @p @DefM'ConsAt (p /\ el)

type T'xCons :: forall k. k -> Type
type T'xCons p =
  forall x el
   . XMethod p DefM'ConsAt x (IdentP'Hole /\ el) Unit
  => (el -> x @*-> Unit)

xCons :: forall @p. T'xCons p
xCons = xConsAt @p _0

type T'xConsIt :: forall k. k -> Type
type T'xConsIt p =
  forall x el it
   . XMethod p DefM'ConsAt x (IdentP'Hole /\ el) Unit
  => Iterable it el
  => (it -> x @*-> Unit)

xConsIt :: forall @p. T'xConsIt p
xConsIt it = forM_ it \el -> xCons @p el

-----------------------------------------

xPushAt
  :: forall @p x param el
   . XMethod p DefM'PushAt x (param /\ el) Unit
  => (param -> el -> x @*-> Unit)
xPushAt param el = xCall @p @DefM'PushAt (param /\ el)

xPush
  :: forall @p x el
   . XMethod p DefM'PushAt x (IdentP'Hole /\ el) Unit
  => (el -> x @*-> Unit)
xPush = xPushAt @p _0

-----------------------------------------

type T'xInsert :: forall k1. k1 -> Type
type T'xInsert p =
  forall x k v
   . XMethod p DefM'Insert x (k /\ v) Unit
  => (k -> v -> x @*-> Unit)

xInsert :: forall @p. T'xInsert p
xInsert k v = xCall @p @DefM'Insert (k /\ v)

-----------------------------------------

xClearAt
  :: forall @p x param
   . XMethod p DefM'ClearAt x param Unit
  => (param -> x @*-> Unit)
xClearAt = xCall @p @DefM'ClearAt

xClear
  :: forall @p x
   . XMethod p DefM'ClearAt x IdentP'Hole Unit
  => x @*-> Unit
xClear = xClearAt @p _0

-----------------------------------------

xDelete
  :: forall @p x k
   . XMethod p DefM'Delete x k Unit
  => (k -> x @*-> Unit)
xDelete = xCall @p @DefM'Delete

-----------------------------------------

type T'xLookup :: forall k1. k1 -> Type
type T'xLookup p =
  forall x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => (k -> x @*-> (Maybe v))

xLookup :: forall @p. T'xLookup p
xLookup = xCall @p @DefM'Lookup

xLookupOrImpl
  :: forall @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => ((Unit -> v) -> k -> x @*-> v)
xLookupOrImpl mkMissing k = xLookup @p k <#> case _ of
  Just v -> v
  _ -> mkMissing unit

xLookupOr
  :: forall @p x k lz v
   . XMethod p DefM'Lookup x k (Maybe v)
  => LazyVal lz v
  => (lz -> k -> x @*-> v)
xLookupOr missing = xLookupOrImpl @p (lazyVal missing)

xHas
  :: forall @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => (k -> x @*-> Boolean)
xHas k = isJust <$> xLookup @p k

type T'xAlter :: forall k1. k1 -> Type
type T'xAlter p =
  forall x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => (k -> (Maybe v -> Maybe v) -> x @*-> Unit)

xAlter :: forall @p. T'xAlter p
xAlter k f = xLookup @p k <#> f >>= case _ of
  Just v -> xInsert @p k v
  _ -> xDelete @p k

xReplace
  :: forall @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => (k -> v -> x @*-> Unit)
xReplace k v = xAlter @p k $ map $ const v

type T'xModify :: forall k1. k1 -> Type
type T'xModify p =
  forall x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => (k -> (v -> v) -> x @*-> Unit)

xModify :: forall @p. T'xModify p
xModify k f = xAlter @p k $ map f

-----------------------------------------

xEntriesAt
  :: forall @p x param entK entV
   . XMethod p DefM'EntriesAt x param (Array (entK /\ entV))
  => (param -> x @*-> (Array (entK /\ entV)))
xEntriesAt = xCall @p @DefM'EntriesAt

xEntries
  :: forall @p x entK entV
   . XMethod p DefM'EntriesAt x IdentP'Hole (Array (entK /\ entV))
  => x @*-> (Array (entK /\ entV))
xEntries = xEntriesAt @p _0

-----------------------------------------

xHeadKeysAt
  :: forall @p x param headK
   . XMethod p DefM'HeadKeysAt x param (Array headK)
  => (param -> x @*-> (Array headK))
xHeadKeysAt = xCall @p @DefM'HeadKeysAt

xHeadKeys
  :: forall @p x headK
   . XMethod p DefM'HeadKeysAt x IdentP'Hole (Array headK)
  => x @*-> (Array headK)
xHeadKeys = xHeadKeysAt @p _0

-----------------------------------------

xHeadEntriesAt
  :: forall @p x param headK headE
   . XMethod p DefM'HeadEntriesAt x param (Array (headK /\ Array headE))
  => (param -> x @*-> (Array (headK /\ Array headE)))
xHeadEntriesAt = xCall @p @DefM'HeadEntriesAt

xHeadEntries
  :: forall @p x headK headE
   . XMethod p DefM'HeadEntriesAt x IdentP'Hole (Array (headK /\ Array headE))
  => x @*-> (Array (headK /\ Array headE))
xHeadEntries = xHeadEntriesAt @p _0

-----------------------------------------

xSizeAt
  :: forall @p x param
   . XMethod p DefM'SizeAt x param Int
  => (param -> x @*-> Int)
xSizeAt = xCall @p @DefM'SizeAt

xSize
  :: forall @p x
   . XMethod p DefM'SizeAt x IdentP'Hole Int
  => x @*-> Int
xSize = xSizeAt @p _0

-----------------------------------------

xHeadSizeAt
  :: forall @p x param
   . XMethod p DefM'HeadSizeAt x param Int
  => (param -> x @*-> Int)
xHeadSizeAt = xCall @p @DefM'HeadSizeAt

xHeadSize
  :: forall @p x
   . XMethod p DefM'HeadSizeAt x IdentP'Hole Int
  => x @*-> Int
xHeadSize = xHeadSizeAt @p _0

-----------------------------------------

type T'xTry e p =
  forall x' x a
   . IsSymbol p
  => Cons p (Ctx'Except e) x' x
  => (RunRowFn x x' a (Either e a))

xTry :: forall @p @e. T'xTry e p
xTry = ctxE'runAt @p

xThrow :: forall @p x e a. XMethod p DefM'Throw x e a => (e -> x @*-> a)
xThrow = xCall @p @DefM'Throw

xThrow_ :: forall @p x e. XMethod p DefM'Throw x e Unit => (e -> x @*-> Unit)
xThrow_ = xCall @p @DefM'Throw

xOk :: forall @p x e a. XMethod p DefM'Throw x e a => (Either e a -> x @*-> a)
xOk res = eOr'_ (\e -> xThrow @p e) pure res

-----------------------------------------

type XParam :: Type -> Type -> Type -> Type
type XParam param x frozen = param

type XFrozen :: Type -> Type -> Type -> Type
type XFrozen param x frozen = frozen

type XX :: Type -> Type -> Type -> Type
type XX param x frozen = x
