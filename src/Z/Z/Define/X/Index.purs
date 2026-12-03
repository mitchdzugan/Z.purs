module Z.Z.Define.X.Index
  ( EffReader'R
  , EffReader'RW
  , EffReader'RWable
  , EffReader'W
  , EffReader(..)
  , RWTag'R
  , RWTag'RW
  , RWTag'W
  , RWableEffReader(..)
  , Rec''XClone
  , Rec''XFreezeEff
  , Rec''XFreezeX
  , Rec''XMk
  , Run
  , ShortcircuitVal(..)
  , T'useDefault
  , T'xConstErr
  , T'xEval
  , T'xExec
  , T'xInvertErr
  , T'xLiftErrAt
  , T'xMapErr
  , T'xMapErrAt
  , T'xRun
  , T'xRunEffA
  , T'xRunEffPromise
  , T'xRunParser
  , T'xRunR
  , T'xShortcircuit
  , T'xTry
  , T'xTryMW
  , T'xTryMW_
  , T'xTryUntil
  , T'xUnwrapErr
  , T'xUnwrapErrAt
  , T'xUnwrapErrAt_
  , T'xUnwrapErr_
  , XAt(..)
  , XReader
  , XXParam
  , XXResult
  , XXType
  , XXfx
  , XXx
  , _xReturn
  , _xThrow
  , class ConsCtx2E
  , class ConsCtx3E
  , class ConsCtxE
  , class ConsX
  , class ConsXMk
  , class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , class XClone
  , class XConsable
  , class XFreezable
  , class XFreeze
  , class XInstFn
  , class XMethod
  , class XMk
  , class XProperty
  , class XSym
  , cloneMImpl
  , freezeMImpl
  , mkMImpl
  , xCall
  , xCloneImpl
  , xConsableEval
  , xConstErr
  , xEval
  , xEval_
  , xExec
  , xExec_
  , xFreezableImpl
  , xFreezeImpl
  , xGet
  , xInstFn
  , xInvertErr
  , xLiftErrAt
  , xMapErr
  , xMapErrAt
  , xMkImpl
  , xOk
  , xReturn
  , xRun
  , xRunEffA
  , xRunEffPromise
  , xRunParser
  , xRunR
  , xRunRMerged
  , xRun_
  , xShortcircuit
  , xThrow
  , xTry
  , xTryMW
  , xTryMW_
  , xTryUntil
  , xUnwrapErr
  , xUnwrapErrAt
  , xUnwrapErrAt_
  , xUnwrapErr_
  ) where

import Prelude

import Data.Either (Either)
import Data.Identity (Identity)
import Data.Maybe (Maybe(..), isJust)
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol)
import Data.Tuple (curry, snd)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Parsing (Parser)
import Prim.Row (class Cons, class Union)
import Type.Proxy (Proxy(..))
import Z.Z.Barlow (class ConstructBarlow'Get')
import Z.Z.Core
  ( class ConsSymbol
  , class Resulting
  , type ($)
  , type ($->)
  , type (:&->)
  , JsError
  , ParseError
  , T'id
  , eOr'_
  , invert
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
  , RunS
  , ctxE'mapAt
  , ctxE'runAt
  , ctxExc'throw
  , ctxR'askAt
  , ctxR'askAtB
  , ctxR'runAt
  , ctxR'runMerged
  )
import Z.Z.ThenableR2
  ( Tag'Sync
  , async'fromEff
  , async'fromEffPromise
  , thenableR'fromSync
  )
import Z.Z.Variant (class IsVariant, var'inj)

type Run x = RunS x

type XReader (a :: Type) = a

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

class (XSym p psym, ConsSymbol psym v x' x) <= ConsX p psym v x' x

instance (XSym p psym, ConsSymbol psym v x' x) => ConsX p psym v x' x

class (ConsX p psym v x' x, XMk v param) <= ConsXMk param p psym v x' x

instance (ConsX p psym v x' x, XMk v param) => ConsXMk param p psym v x' x

class XConsable
  :: forall k1 k2. k1 -> k2 -> Row Type -> Row Type -> Type -> Constraint
class XConsable xkspec xvspec x' x param | xkspec xvspec x' -> x param where
  xConsableEval :: forall a. RunRowMw x x' a a $-> param

instance
  ( Union xNew x' x
  , XMk (Record xNew) param
  ) =>
  XConsable (Record xNew) _xvspec x' x param where
  xConsableEval param m =
    unsafeRunEffM (xMkImpl @(Record xNew) param) >>= \v -> ctxR'runMerged v m
else instance
  ( XSym xkspec p
  , ConsSymbol p v x' x
  , XMk v param
  ) =>
  XConsable xkspec v x' x param where
  xConsableEval param m =
    unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @p v m

type T'xEval finT v p =
  forall x' x param a
   . XConsable p v x' x param
  => RunRowMw x x' a a (finT param)

xEval :: forall @p @v. T'xEval (->) v p
xEval = xConsableEval @p @v

xEval_ :: forall @p @v. T'xEval T'useDefault v p
xEval_ = xEval @p @v defDefault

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

foreign import data Rec''XFreezeEff :: Symbol -> Type -> Row Type -> Type

instance
  ( XFreeze focusV focusFrozen
  , ConsSymbol p focusV r' r
  ) =>
  RowHandler (Rec''XFreezeEff p focusV r) { | r } (Effect focusFrozen) where
  handleRow param = xFreezeImpl @focusV $ rec'get @p param

foreign import data Rec''XFreezeX
  :: Row Type -> Symbol -> Type -> Row Type -> Type

instance
  ( XFreeze focusV focusFrozen
  , ConsSymbol p focusV r' r
  , ConsSymbol p focusV x' x
  ) =>
  RowHandler (Rec''XFreezeX x p focusV r) Unit (Run x focusFrozen) where
  handleRow _ = ctxR'askAt @p <#> xFreezeImpl @focusV <#> unsafePerformEffect

instance
  ( Def'FreezeM v Effect frozen
  ) =>
  XFreeze (EffReader v) frozen where
  xFreezeImpl = freezeMImpl <<< unwrap
else instance
  ( RowMRecordMap Rec''XFreezeEff vRow vRL { | vRow } Effect resRow resRL
  ) =>
  XFreeze (Record vRow) (Record resRow) where
  xFreezeImpl = rowRec @Rec''XFreezeEff @vRow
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

class XFreezable xkspec x frozen | xkspec x -> frozen where
  xFreezableImpl :: RunFn x frozen T'id

instance
  ( RowMRecordMap (Rec''XFreezeX x) xsubset xsubsetRL Unit (Run x)
      frozenRow
      frozenRL
  ) =>
  XFreezable (Record xsubset) x (Record frozenRow) where
  xFreezableImpl = thenableR'fromSync (rowRec @(Rec''XFreezeX x) @xsubset unit)
else instance
  ( ConsX xkspec p v x' x
  , XFreeze v frozen
  ) =>
  XFreezable xkspec x frozen where
  xFreezableImpl = ctxR'askAt @p <#> unsafePerformEffect <<< xFreezeImpl @v

type T'xRun :: forall k1 k2. (Type -> Type -> Type) -> k1 -> k2 -> Type
type T'xRun finT v p =
  forall x' x param frozen a
   . XConsable p v x' x param
  => XFreezable p x frozen
  => RunRowMw x x' a (a /\ frozen) (finT param)

xRun :: forall @p @v. T'xRun (->) v p
xRun param m = xEval @p @v param $ m >>= \a -> xFreezableImpl @p <#> (/\) a

xRun_ :: forall @p @v. T'xRun T'useDefault v p
xRun_ = xRun @p @v defDefault

-------

type T'xExec :: forall k. (Type -> Type -> Type) -> Type -> k -> Type
type T'xExec finT v p =
  forall x' x param frozen
   . XConsable p v x' x param
  => XFreezable p x frozen
  => RunRowMw x x' Unit frozen (finT param)

xExec :: forall @p @v. T'xExec (->) v p
xExec param m = xRun @p @v param m <#> snd

xExec_ :: forall @p @v. T'xExec T'useDefault v p
xExec_ = xExec @p @v defDefault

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

-----------------------------------------

class ConsCtxE
  :: forall k. k -> Symbol -> Type -> Row Type -> Row Type -> Constraint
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

class ConsCtx2E
  :: forall k
   . k
  -> Symbol
  -> Type
  -> Type
  -> Row Type
  -> Row Type
  -> Row Type
  -> Constraint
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

class ConsCtx3E
  :: forall k
   . k
  -> Symbol
  -> Type
  -> Type
  -> Type
  -> Row Type
  -> Row Type
  -> Row Type
  -> Row Type
  -> Constraint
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

_xThrow :: forall @p psym x' x e. ConsCtxE p psym e x' x => RunFn x Unit $-> e
_xThrow = xThrow @p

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

--------------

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

--------------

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

--------------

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

--------------

type T'xShortcircuit a p =
  forall psym x' x
   . ConsCtxE p psym (ShortcircuitVal a) x' x
  => RunRowMw x x' a a T'id

newtype ShortcircuitVal v = ShortcircuitVal v

derive instance Newtype (ShortcircuitVal v) _

derive newtype instance (Def'Default v) => Def'Default (ShortcircuitVal v)

xShortcircuit :: forall @p @a. T'xShortcircuit a p
xShortcircuit m = xTry @p m <#> eOr'_ unwrap identity

xReturn
  :: forall @p psym x' x v a
   . ConsCtxE p psym (ShortcircuitVal v) x' x
  => RunFn x a $-> v
xReturn v = xThrow @p (wrap v)

_xReturn
  :: forall @p psym x' x v
   . ConsCtxE p psym (ShortcircuitVal v) x' x
  => RunFn x Unit $-> v
_xReturn v = _xThrow @p (wrap v)

-----------------------------------------

type T'xRunR p psym =
  forall r x' x a
   . ConsX p psym r x' x
  => RunRowMw x x' a a $-> r

xRunR :: forall @p psym. T'xRunR p psym
xRunR = ctxR'runAt @psym

type T'xRunRMerged =
  forall rt xNew x' x a
   . Union xNew x' x
  => RunRt rt x
  => RunRt rt x'
  => Record xNew
  -> Run' rt x a
  -> Run' rt x' a

xRunRMerged :: T'xRunRMerged
xRunRMerged = ctxR'runMerged

-----------------------------------------

type XXParam :: Type -> Type -> Type -> Type
type XXParam param x frozen = param

type XXResult :: Type -> Type -> Type -> Type
type XXResult param x frozen = frozen

type XXx :: Type -> Type -> Type -> Type
type XXx param x frozen = x

type XXfx = Type -> Type -> Type -> Type

type XXType = XXfx -> Type