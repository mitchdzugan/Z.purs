module Z.Z.X2.Core
  ( EffReader'R
  , EffReader'RW
  , EffReader'RWable
  , EffReader'W
  , EffReader(..)
  , RWTag'R
  , RWTag'RW
  , RWTag'W
  , RWableEffReader(..)
  , Rec''XCloneEff
  , Rec''XCloneX
  , Rec''XFreezeEff
  , Rec''XFreezeX
  , Rec''XMk
  , Run
  , T'useDefault
  , T'xEval
  , T'xExec
  , T'xRun
  , XAt
  , XPermit(..)
  , XReader
  , XXParam
  , XXResult
  , XXType
  , XXfx
  , XXx
  , class ConsXSym
  , class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , class UnionToConsRL
  , class Union_To
  , class XClone
  , class XConsable
  , class XFreezable
  , class XFreeze
  , class XInstFn
  , class XMethod
  , class XMk
  , class XSym
  , cloneMImpl
  , freezeMImpl
  , mkMImpl
  , xCall
  , xCloneImpl
  , xConsableEval
  , xDo
  , xEval
  , xEval_
  , xExec
  , xExec_
  , xExtract
  , xExtractFrom
  , xExtractable
  , xExtractable'union
  , xExtractable'unionTo
  , xExtractableUnionTo
  , xFreezableImpl
  , xFreeze
  , xFreezeImpl
  , xInstFn
  , xMkImpl
  , xPermit
  , xRun
  , xRunR
  , xRunRMerged
  , xRun_
  ) where

import Z.Z.X2.UtilPrelude

import Data.Lens (view)
import Debug (traceM)
import Prim.RowList as RL
import Type.RowList (class ListToRow)
import Z.EXTERNAL.BARLOW.Barlow (barlow)
import Z.Z.ThenableR2 (thenableR'ask)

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

foreign import data Rec''XCloneEff :: Symbol -> Type -> Row Type -> Type

instance
  ( XClone focus
  , ConsSymbol p focus param' param
  ) =>
  RowHandler (Rec''XCloneEff p focus param) { | param } (Effect focus) where
  handleRow param = xCloneImpl @focus $ rec'get @p param

instance
  ( Def'CloneM v Effect
  ) =>
  XClone (EffReader v) where
  xCloneImpl v = wrap <$> cloneMImpl @v (unwrap v)
else instance
  ( RowMRecordMap Rec''XCloneEff vRow vRowList { | vRow } Effect vRow vRowList
  ) =>
  XClone (Record vRow) where
  xCloneImpl = rowRec @Rec''XCloneEff @vRow
else instance
  XClone v where
  xCloneImpl = pure

foreign import data Rec''XCloneX
  :: Symbol -> Type -> Row Type -> Type

instance
  ( XClone focus
  , IsSymbol p
  ) =>
  RowHandler (Rec''XCloneX p focus r) Unit (Identity (focus -> focus)) where
  handleRow _ = do
    traceM { mkCloner: reflectSymbol (Proxy @p) }
    pure $ xCloneImpl @focus >>> unsafePerformEffect

foreign import js_xExtractable_mk
  :: forall xcl xs. Record xcl -> XExtractable xs

xExtractable
  :: forall @xs xsNub xsNubRL xcl xclRL
   . RowMRecordMap Rec''XCloneX xsNub xsNubRL Unit Identity xcl xclRL
  => Nub xs xsNub
  => XExtractable xs
xExtractable = js_xExtractable_mk $ unwrap (rowRec @Rec''XCloneX @xsNub unit)

foreign import js_xExtractable_union
  :: forall x1 x2 xu. XExtractable x1 -> XExtractable x2 -> XExtractable xu

class UnionToConsRL xi xiRL xo xoRL xnRL xn | xi xiRL xo xoRL xnRL -> xn

instance
  ListToRow xnRL xn =>
  UnionToConsRL xo RL.Nil xo RL.Nil xnRL xn
else instance
  ListToRow xnRL xn =>
  UnionToConsRL xo (RL.Cons p v xoRL) xo (RL.Cons p v xoRL) xnRL xn
else instance
  ( Cons p v xoTail xo
  , UnionToConsRL xi xiRL xoTail xoTailRL (RL.Cons p v xnRL) xn
  ) =>
  UnionToConsRL xi xiRL xo (RL.Cons p v xoTailRL) xnRL xn

class
  Union_To
    (xi :: Row Type)
    (xo :: Row Type)
    (xn :: Row Type)
  | xi xo -> xn where
  xExtractableUnionTo :: XExtractable xi -> XExtractable xo

instance
  ( RL.RowToList xi xiRL
  , RL.RowToList xo xoRL
  , UnionToConsRL xi xiRL xo xoRL RL.Nil xn
  , Nub xn xnn
  , RowMRecordMap Rec''XCloneX xnn xnnRL Unit Identity xc xcRL
  ) =>
  Union_To xi xo xn where
  xExtractableUnionTo = js_xExtractable_union (xExtractable @xn)

xExtractable'union
  :: forall x1 @x2 x2n x2nRL x2c x2cRL xu
   . RowMRecordMap Rec''XCloneX x2n x2nRL Unit Identity x2c x2cRL
  => Nub x2 x2n
  => Union x2 x1 xu
  -- => UnionTo x1 xu x2
  => XExtractable x1
  -> XExtractable xu
xExtractable'union cl1 = js_xExtractable_union (xExtractable @x2) cl1

xExtractable'unionTo
  :: forall x1 @x2 x2n x2nRL x2c x2cRL xu
   . RowMRecordMap Rec''XCloneX x2n x2nRL Unit Identity x2c x2cRL
  => Nub x2 x2n
  -- => Union x2 x1 xu
  => UnionTo x1 xu x2
  => XExtractable x1
  -> XExtractable xu
xExtractable'unionTo cl1 = js_xExtractable_union (xExtractable @x2) cl1

xExtractFrom
  :: forall rt xc @x' @x
   . RunRt rt x
  => Union x' xc x
  -- => UnionTo xc x x'
  => XExtractable xc
  -> Run' rt x (XExtracted xc)
xExtractFrom cl = ctx'clone cl

xExtract
  :: forall rt @xc x' x xcNub xcNubRL xcl xclRL
   . RowMRecordMap Rec''XCloneX xcNub xcNubRL Unit Identity xcl xclRL
  => Union x' xc x
  -- => UnionTo xc x x'
  => Nub xc xcNub
  => RunRt rt x
  => Run' rt x (XExtracted xc)
xExtract = ctx'clone (xExtractable @xc)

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

class ConsXSym
  :: forall k1 k2. k1 -> Symbol -> k2 -> Row k2 -> Row k2 -> Constraint
class (XSym p psym, ConsSymbol psym v x' x) <= ConsXSym p psym v x' x

instance (XSym p psym, ConsSymbol psym v x' x) => ConsXSym p psym v x' x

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
  ( ConsXSym xkspec p v x' x
  , XMk v param
  ) =>
  XConsable xkspec v x' x param where
  xConsableEval param m =
    unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @p v m

type T'xEval :: forall k1 k2. (Type -> Type -> Type) -> k2 -> k1 -> Type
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

class XFreezable :: forall k. k -> Row Type -> Type -> Constraint
class XFreezable xkspec x frozen | xkspec x -> frozen where
  xFreezableImpl :: RunFn x frozen T'id

instance
  RowMRecordMap (Rec''XFreezeX x) xsub xsubRL Unit (Run x) frozen frozenRL =>
  XFreezable (Record xsub) x (Record frozen) where
  xFreezableImpl = thenableR'fromSync (rowRec @(Rec''XFreezeX x) @xsub unit)
else instance
  ( ConsXSym xkspec p v x' x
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

xFreeze
  :: forall rt @p plns x @value frozen
   . ConstructBarlow'Get' p plns (Ctx x) value
  => XFreeze value frozen
  => RunRt rt x
  => Run' rt x frozen
xFreeze = ctxR'askAtB @p <#> xFreezeImpl @value <#> unsafePerformEffect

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

ctxR'askAtB
  :: forall @p plns rt @v x
   . ConstructBarlow'Get' p plns (Ctx x) v
  => RunRt rt x
  => Run' rt x v
ctxR'askAtB = thenableR'ask <#> (view (barlow @p))

class XMethod
  :: forall k1 k2. k1 -> k2 -> Row Type -> Type -> Type -> Constraint
class XMethod p tag x param result | p tag x -> param result where
  xCall :: RunFn x result ((->) param)

instance
  ( XInstFn tag value param result
  , ConstructBarlow'Get' p plns (Ctx x) value
  ) =>
  XMethod p tag x param result where
  xCall param =
    ctxR'askAtB @p @value <#> \v -> unsafePerformEffect (xInstFn @tag param v)

-----------------------------------------

type T'xRunR :: forall k. k -> Symbol -> Type
type T'xRunR p psym =
  forall r x' x a. ConsXSym p psym r x' x => RunRowMw x x' a a $-> r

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

newtype XPermit = XPermit Unit

xPermit
  :: forall @p psym x' x a
   . ConsXSym p psym XPermit x' x
  => RunRowMw x x' a a T'id
xPermit = xRunR @p (XPermit unit)

xDo
  :: forall @effAt effAtLns x a
   . ConstructBarlow'Get' effAt effAtLns (Ctx x) XPermit
  => RunFn x a $-> Eff'At effAt a
xDo = unsafeRunEffM <<< unwrap

-----------------------------------------

type XXParam :: Type -> Type -> Type -> Type
type XXParam param x frozen = param

type XXResult :: Type -> Type -> Type -> Type
type XXResult param x frozen = frozen

type XXx :: Type -> Type -> Type -> Type
type XXx param x frozen = x

type XXfx = Type -> Type -> Type -> Type

type XXType = XXfx -> Type
