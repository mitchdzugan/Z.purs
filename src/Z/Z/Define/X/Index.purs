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
  , T'xConstErr
  , T'xEval
  , T'xExec
  , T'xFreeze
  , T'xInsert
  , T'xInvertErr
  , T'xLiftErrAt
  , T'xLookup
  , T'xMapErr
  , T'xMapErrAt
  , T'xModify
  , T'xRun
  , T'xRunEffA
  , T'xRunEffPromise
  , T'xRunParser
  , T'xShortcircuit
  , T'xTry
  , T'xTryMW
  , T'xTryMW_
  , T'xTryUntil
  , T'xUnwrapErr
  , T'xUnwrapErrAt
  , T'xUnwrapErrAt_
  , T'xUnwrapErr_
  , T'xView
  , XAt(..)
  , XFrozen
  , XParam
  , XX
  , class ConsCtx2E
  , class ConsCtx3E
  , class ConsCtxE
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
  , class XSym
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
  , xConstErr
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
  , xInvertErr
  , xLiftErrAt
  , xLookup
  , xLookupOr
  , xMapErr
  , xMapErrAt
  , xMkImpl
  , xModify
  , xOk
  , xPush
  , xPushAt
  , xReplace
  , xRun
  , xRunEffA
  , xRunEffPromise
  , xRunParser
  , xRun_
  , xShortcircuit
  , xSize
  , xSizeAt
  , xThrow
  , xThrow_
  , xTry
  , xTryMW
  , xTryMW_
  , xTryUntil
  , xUnwrapErr
  , xUnwrapErrAt
  , xUnwrapErrAt_
  , xUnwrapErr_
  , xView
  ) where

import Prelude

import Data.Either (Either)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol)
import Data.Tuple (curry, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Parsing (Parser)
import Prim.Row (class Cons)
import Type.Proxy (Proxy(..))
import Z.Z.Barlow (class ConstructBarlow'Get')
import Z.Z.Core
  ( class ConsSymbol
  , class LazyVal
  , class Resulting
  , type ($)
  , type ($->)
  , type (&->)
  , type (:&->)
  , type (<<<)
  , JsError(..)
  , ParseError
  , T'comp
  , T'id
  , eOr'_
  , invert
  , lazyVal
  , may'_
  , rec'get
  , resultVal
  , runParser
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
import Z.Z.It (class Iterable, forM_, reduceM)
import Z.Z.Promise (EffPromise)
import Z.Z.Row
  ( class RowHandler
  , class RowMRecordMap
  , class RowMRecordMapTo
  , rowRec
  )
import Z.Z.Run2
  ( class RunRt
  , Ctx'Except
  , Run'
  , RunA
  , RunFn
  , RunRowMw
  , ctxE'mapAt
  , ctxE'runAt
  , ctxExc'throw
  , ctxR'askAt
  , ctxR'askAtB
  , ctxR'runAt
  )
import Z.Z.ThenableR2 (async'fromEff, async'fromEffPromise)
import Z.Z.Variant (class IsVariant, var'inj)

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

class XSym :: forall k1. k1 -> Symbol -> Constraint
class XSym p psym | p -> psym

newtype XAt :: forall k. k -> Type
newtype XAt p = XAt (Proxy p)

instance XSym (XAt p) p
else instance XSym p p

type T'xEval finT psym v p =
  forall x' x param a
   . XSym p psym
  => IsSymbol psym
  => Cons psym v x' x
  => XMk v param
  => RunRowMw x x' a a (finT param)

xEval :: forall @p @v psym. T'xEval (->) psym v p
xEval param m = unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @psym v m

xEval_ :: forall @p @v psym. T'xEval T'useDefault psym v p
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

type T'xRun :: forall k. (Type -> Type -> Type) -> Symbol -> Type -> k -> Type
type T'xRun finT psym v p =
  forall x' x param frozen a
   . XSym p psym
  => IsSymbol psym
  => Cons psym v x' x
  => XMk v param
  => XFreeze v frozen
  => RunRowMw x x' a (a /\ frozen) (finT param)

xRun :: forall @p @v psym. T'xRun (->) psym v p
xRun param m = xEval @p param do
  a <- m
  frozen <- ctxR'askAt @psym <#> unsafePerformEffect <<< xFreezeImpl @v
  pure (a /\ frozen)

xRun_ :: forall @p @v psym. T'xRun T'useDefault psym v p
xRun_ = xRun @p defDefault

-------

type T'xExec :: forall k. (Type -> Type -> Type) -> Type -> k -> Type
type T'xExec finT v p =
  forall psym x' x param frozen
   . XSym p psym
  => IsSymbol psym
  => Cons psym v x' x
  => XMk v param
  => XFreeze v frozen
  => RunRowMw x x' Unit frozen (finT param)

xExec :: forall @p @v. T'xExec (->) v p
xExec param m = xRun @p param m <#> snd

xExec_ :: forall @p @v. T'xExec T'useDefault v p
xExec_ = xExec @p defDefault

-------------------------------------------------------------------
class XMethod
  :: forall k1 k2. k1 -> k2 -> Row Type -> Type -> Type -> Constraint
class XMethod p tag x param result | p tag x -> param result where
  xCall :: RunFn x result ((->) param)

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
  xGet :: RunFn x result T'id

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
  => RunFn x frozen T'id

xFreeze :: forall @p @v. T'xFreeze v p
xFreeze = ctxR'askAtB @p @v <#> \v -> unsafePerformEffect $ xFreezeImpl v

-----------------------------------------

type T'xView v p =
  forall plns x frozen
   . ConstructBarlow'Get' p plns (Record x) v
  => XFreeze v frozen
  => RunFn x frozen T'id

xView :: forall @p @v. T'xView v p
xView = ctxR'askAtB @p @v <#> \v -> unsafePerformEffect $ xFreezeImpl v

-----------------------------------------

foreign import data DefL'Assign :: Type

type DefM'Assign = DefL'Method DefL'Assign

xAssign
  :: forall @p x param
   . XMethod p DefM'Assign x param Unit
  => RunFn x Unit $-> param
xAssign = xCall @p @DefM'Assign

-----------------------------------------

xAddAt
  :: forall @p x param it
   . XMethod p DefM'AddAt x (param /\ it) Unit
  => RunFn x Unit $ param :&-> it
xAddAt = curry (xCall @p @DefM'AddAt)

xAdd
  :: forall @p x it
   . XMethod p DefM'AddAt x (IdentP'Hole /\ it) Unit
  => RunFn x Unit $-> it
xAdd = xAddAt @p _0

-----------------------------------------

type T'xConsAt :: forall k. k -> Type
type T'xConsAt p =
  forall x param el
   . XMethod p DefM'ConsAt x (param /\ el) Unit
  => RunFn x Unit $ param :&-> el

xConsAt :: forall @p. T'xConsAt p
xConsAt = curry (xCall @p @DefM'ConsAt)

type T'xCons :: forall k. k -> Type
type T'xCons p =
  forall x el
   . XMethod p DefM'ConsAt x (IdentP'Hole /\ el) Unit
  => RunFn x Unit $-> el

xCons :: forall @p. T'xCons p
xCons = xConsAt @p _0

type T'xConsIt :: forall k. k -> Type
type T'xConsIt p =
  forall x el it
   . XMethod p DefM'ConsAt x (IdentP'Hole /\ el) Unit
  => Iterable it el
  => RunFn x Unit $-> it

xConsIt :: forall @p. T'xConsIt p
xConsIt it = forM_ it \el -> xCons @p el

-----------------------------------------

xPushAt
  :: forall @p x param el
   . XMethod p DefM'PushAt x (param /\ el) Unit
  => RunFn x Unit $ param :&-> el
xPushAt = curry (xCall @p @DefM'PushAt)

xPush
  :: forall @p x el
   . XMethod p DefM'PushAt x (IdentP'Hole /\ el) Unit
  => RunFn x Unit $-> el
xPush = xPushAt @p _0

-----------------------------------------

type T'xInsert :: forall k1. k1 -> Type
type T'xInsert p =
  forall x k v
   . XMethod p DefM'Insert x (k /\ v) Unit
  => RunFn x Unit $ k :&-> v

xInsert :: forall @p. T'xInsert p
xInsert = curry (xCall @p @DefM'Insert)

-----------------------------------------

xClearAt
  :: forall @p x param
   . XMethod p DefM'ClearAt x param Unit
  => RunFn x Unit ((->) param)
xClearAt = xCall @p @DefM'ClearAt

xClear
  :: forall @p x
   . XMethod p DefM'ClearAt x IdentP'Hole Unit
  => RunFn x Unit T'id
xClear = xClearAt @p _0

-----------------------------------------

xDelete
  :: forall @p x k
   . XMethod p DefM'Delete x k Unit
  => RunFn x Unit $-> k
xDelete = xCall @p @DefM'Delete

-----------------------------------------

type T'xLookup :: forall k1. k1 -> Type
type T'xLookup p =
  forall x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => RunFn x (Maybe v) $-> k

xLookup :: forall @p. T'xLookup p
xLookup = xCall @p @DefM'Lookup

xLookupOrImpl
  :: forall @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => RunFn x v $ (Unit -> v) :&-> k
xLookupOrImpl mkMissing k = xLookup @p k <#> case _ of
  Just v -> v
  _ -> mkMissing unit

xLookupOr
  :: forall @p x k lz v
   . XMethod p DefM'Lookup x k (Maybe v)
  => LazyVal lz v
  => RunFn x v $ lz :&-> k
xLookupOr missing = xLookupOrImpl @p (lazyVal missing)

xHas
  :: forall @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => RunFn x Boolean $-> k
xHas k = isJust <$> xLookup @p k

type T'xAlter :: forall k1. k1 -> Type
type T'xAlter p =
  forall x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => RunFn x Unit $ k :&-> (Maybe v -> Maybe v)

xAlter :: forall @p. T'xAlter p
xAlter k f = xLookup @p k <#> f >>= case _ of
  Just v -> xInsert @p k v
  _ -> xDelete @p k

xReplace
  :: forall @p x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => RunFn x Unit $ k :&-> v
xReplace k v = xAlter @p k $ map $ const v

type T'xModify :: forall k1. k1 -> Type
type T'xModify p =
  forall x k v
   . XMethod p DefM'Lookup x k (Maybe v)
  => XMethod p DefM'Insert x (k /\ v) Unit
  => XMethod p DefM'Delete x k Unit
  => RunFn x Unit $ k :&-> (v -> v)

xModify :: forall @p. T'xModify p
xModify k f = xAlter @p k $ map f

-----------------------------------------

xEntriesAt
  :: forall @p x param entK entV
   . XMethod p DefM'EntriesAt x param (Array (entK /\ entV))
  => RunFn x (Array (entK /\ entV)) $-> param
xEntriesAt = xCall @p @DefM'EntriesAt

xEntries
  :: forall @p x entK entV
   . XMethod p DefM'EntriesAt x IdentP'Hole (Array (entK /\ entV))
  => RunFn x (Array (entK /\ entV)) T'id
xEntries = xEntriesAt @p _0

-----------------------------------------

xHeadKeysAt
  :: forall @p x param headK
   . XMethod p DefM'HeadKeysAt x param (Array headK)
  => RunFn x (Array headK) $-> param
xHeadKeysAt = xCall @p @DefM'HeadKeysAt

xHeadKeys
  :: forall @p x headK
   . XMethod p DefM'HeadKeysAt x IdentP'Hole (Array headK)
  => RunFn x (Array headK) T'id
xHeadKeys = xHeadKeysAt @p _0

-----------------------------------------

xHeadEntriesAt
  :: forall @p x param headK headE
   . XMethod p DefM'HeadEntriesAt x param (Array (headK /\ Array headE))
  => RunFn x (Array (headK /\ Array headE)) $-> param
xHeadEntriesAt = xCall @p @DefM'HeadEntriesAt

xHeadEntries
  :: forall @p x headK headE
   . XMethod p DefM'HeadEntriesAt x IdentP'Hole (Array (headK /\ Array headE))
  => RunFn x (Array (headK /\ Array headE)) T'id
xHeadEntries = xHeadEntriesAt @p _0

-----------------------------------------

xSizeAt
  :: forall @p x param
   . XMethod p DefM'SizeAt x param Int
  => RunFn x Int $-> param
xSizeAt = xCall @p @DefM'SizeAt

xSize
  :: forall @p x
   . XMethod p DefM'SizeAt x IdentP'Hole Int
  => RunFn x Int T'id
xSize = xSizeAt @p _0

-----------------------------------------

xHeadSizeAt
  :: forall @p x param
   . XMethod p DefM'HeadSizeAt x param Int
  => RunFn x Int $-> param
xHeadSizeAt = xCall @p @DefM'HeadSizeAt

xHeadSize
  :: forall @p x
   . XMethod p DefM'HeadSizeAt x IdentP'Hole Int
  => RunFn x Int T'id
xHeadSize = xHeadSizeAt @p _0

-----------------------------------------

class
  ( XSym p psym
  , ConsSymbol psym (Ctx'Except e) x' x
  ) <=
  ConsCtxE p psym e x' x

instance
  ( XSym p psym
  , ConsSymbol psym (Ctx'Except e) x' x
  ) =>
  ConsCtxE p psym e x' x

class
  ( ConsCtxE p psym e' x'' x'
  , ConsCtxE p psym e x' x
  ) <=
  ConsCtx2E p psym e' e x'' x' x

instance
  ( ConsCtxE p psym e' x'' x'
  , ConsCtxE p psym e x' x
  ) =>
  ConsCtx2E p psym e' e x'' x' x

class
  ( ConsCtxE p psym e'' x''' x''
  , ConsCtx2E p psym e' e x'' x' x
  ) <=
  ConsCtx3E p psym e'' e' e x''' x'' x' x

instance
  ( ConsCtxE p psym e'' x''' x''
  , ConsCtx2E p psym e' e x'' x' x
  ) =>
  ConsCtx3E p psym e'' e' e x''' x'' x' x

type T'xTry psym e p =
  forall x' x a
   . ConsCtxE p psym e x' x
  => RunRowMw x x' a (Either e a) T'id

xTry :: forall @p @e psym. T'xTry psym e p
xTry = ctxE'runAt @psym

xThrow :: forall @p psym x' x e a. ConsCtxE p psym e x' x => RunFn x a $-> e
xThrow e = ctxR'askAt @psym <#> unsafePerformEffect <<< ctxExc'throw e

xThrow_ :: forall @p psym x' x e. ConsCtxE p psym e x' x => RunFn x Unit $-> e
xThrow_ = xThrow @p

xOk
  :: forall @p psym x' x e a. ConsCtxE p psym e x' x => RunFn x a $-> Either e a
xOk res = eOr'_ (\e -> xThrow @p e) pure res

type T'xMapErr psym p =
  forall x'' x' x e' e a
   . ConsCtx2E p psym e' e x'' x' x
  => RunRowMw x x' a a $-> (e -> e')

xMapErr :: forall @p psym. T'xMapErr psym p
xMapErr = ctxE'mapAt @psym

type T'xConstErr p =
  forall psym x'' x' x e' e a
   . ConsCtx2E p psym e' e x'' x' x
  => RunRowMw x x' a a $-> e'

xConstErr :: forall @p. T'xConstErr p
xConstErr v = xMapErr @p (const v)

type T'xMapErrAt sym p =
  forall psym x'' x' x e' e a evt v' v
   . ConsCtx2E p psym evt e x'' x' x
  => ConsSymbol sym e' v' v
  => IsVariant evt v
  => RunRowMw x x' a a $-> (e -> e')

xMapErrAt :: forall @p @sym. T'xMapErrAt sym p
xMapErrAt f = xMapErr @p (var'inj @sym <<< f)

type T'xLiftErrAt sym p =
  forall psym x'' x' x e a evt v' v
   . ConsCtx2E p psym evt e x'' x' x
  => ConsSymbol sym e v' v
  => IsVariant evt v
  => RunRowMw x x' a a T'id

xLiftErrAt :: forall @p @sym. T'xLiftErrAt sym p
xLiftErrAt = xMapErrAt @p @sym identity

type T'xInvertErr p =
  forall psym x'' x' x e a
   . ConsCtx2E p psym e a x'' x' x
  => RunRowMw x x' e a T'id

xInvertErr :: forall @p. T'xInvertErr p
xInvertErr m = xTry @p m <#> invert >>= xOk @p

type T'xUnwrapErr p =
  forall psym x' x e f a
   . ConsCtxE p psym e x' x
  => Resulting f
  => RunFn x a $ e :&-> f a

xUnwrapErr :: forall @p. T'xUnwrapErr p
xUnwrapErr e = resultVal >>> may'_ (xThrow @p e) pure

type T'xUnwrapErr_ p =
  forall psym x' x e f a
   . ConsCtxE p psym e x' x
  => Resulting f
  => Def'Default e
  => RunFn x a $-> f a

xUnwrapErr_ :: forall @p. T'xUnwrapErr_ p
xUnwrapErr_ = xUnwrapErr @p defDefault

type T'xUnwrapErrAt sym p =
  forall psym x' x e f a evt v' v
   . ConsCtxE p psym evt x' x
  => ConsSymbol sym e v' v
  => IsVariant evt v
  => Resulting f
  => RunFn x a $ e :&-> f a

xUnwrapErrAt :: forall @p @sym. T'xUnwrapErrAt sym p
xUnwrapErrAt e = xUnwrapErr @p (var'inj @sym e)

type T'xUnwrapErrAt_ sym p =
  forall psym x' x e f a evt v' v
   . ConsCtxE p psym evt x' x
  => ConsSymbol sym e v' v
  => IsVariant evt v
  => Resulting f
  => Def'Default e
  => RunFn x a $-> f a

xUnwrapErrAt_ :: forall @p @sym. T'xUnwrapErrAt_ sym p
xUnwrapErrAt_ = xUnwrapErrAt @p @sym defDefault

type T'xTryUntil p =
  forall psym rt x''' x'' x' x e a
   . ConsCtx3E p psym e a e x''' x'' x' x
  => RunRt rt x''
  => RunRt rt x'
  => RunRt rt x
  => (Run' rt x a -> Array (e -> Run' rt x a) -> Run' rt x'' a)

xTryUntil :: forall @p. T'xTryUntil p
xTryUntil try1 tryRest = xInvertErr @p $ xInvertErr @p try1 >>= \e1 ->
  reduceM (\e tryN -> xInvertErr @p $ tryN e) e1 tryRest

type T'xTryMW p =
  forall psym rt x'' x' x e a
   . ConsCtx2E p psym e e x'' x' x
  => RunRt rt x'
  => RunRt rt x
  => ((Either e a -> Run' rt x' (Either e a)) -> Run' rt x a -> Run' rt x' a)

xTryMW :: forall @p. T'xTryMW p
xTryMW handle m = xTry @p m >>= handle >>= xOk @p

type T'xTryMW_ p =
  forall psym rt x'' x' x e a
   . ConsCtx2E p psym e e x'' x' x
  => RunRt rt x'
  => RunRt rt x
  => ((Either e a -> Run' rt x' Unit) -> Run' rt x a -> Run' rt x' a)

xTryMW_ :: forall @p. T'xTryMW_ p
xTryMW_ handle = xTryMW @p (\res -> handle res *> pure res)

type T'xRunEffPromise p =
  forall psym x' x a. ConsCtxE p psym JsError x' x => EffPromise a -> RunA x a

xRunEffPromise :: forall @p. T'xRunEffPromise p
xRunEffPromise effP = async'fromEffPromise effP >>= xOk @p

type T'xRunEffA p =
  forall psym x' x a. ConsCtxE p psym JsError x' x => Effect a -> RunA x a

xRunEffA :: forall @p. T'xRunEffA p
xRunEffA eff = async'fromEff eff >>= xOk @p

type T'xRunParser p =
  forall psym s x' x a
   . ConsCtxE p psym ParseError x' x
  => RunFn x a (s :&-> Parser s a)

xRunParser :: forall @p. T'xRunParser p
xRunParser s pr = xOk @p $ runParser s pr

type T'xShortcircuit a p =
  forall psym x' x
   . ConsCtxE p psym a x' x
  => RunRowMw x x' a a T'id

xShortcircuit :: forall @p @a. T'xShortcircuit a p
xShortcircuit m = xTry @p @a m <#> eOr'_ identity identity

-----------------------------------------

type XParam :: Type -> Type -> Type -> Type
type XParam param x frozen = param

type XFrozen :: Type -> Type -> Type -> Type
type XFrozen param x frozen = frozen

type XX :: Type -> Type -> Type -> Type
type XX param x frozen = x
