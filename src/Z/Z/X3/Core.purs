module Z.Z.X3.Core
  ( Rec''XCloneEff
  , Rec''XCloneX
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
  , class PNubbed
  , class XClone
  , class XConsableEval
  , class XFreeze
  , class XInstFn
  , class XMethod
  , class XMk
  , class XSym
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

import Z.Z.X3.UtilPrelude

import Data.Lens (view)
import Debug (traceM)
import Unsafe.Coerce (unsafeCoerce)
import Z.EXTERNAL.BARLOW.Barlow (barlow)
import Z.Z.Define.Effect
  ( class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , EffReader
  , cloneMImpl
  , freezeMImpl
  , mkMImpl
  )
import Z.Z.PartialRow
  ( class PConsSym
  , class PRowToRow
  , class PUnionRows
  , class PUnionTo
  , PCons
  , PartialRow
  )

type Run x = RunS x

type XReader (a :: Type) = a

-------------------------------------------------------------------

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

-------------------------------------------------------------------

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

-------------------------------------------------------------------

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
  :: PartialRow -> Symbol -> Type -> Row Type -> Type

instance
  ( XFreeze focusV focusFrozen
  , PConsSym p focusV x' x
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

-------------------------------------------------------------------

foreign import js_xExtractable_mk
  :: forall xcl xs. Record xcl -> XExtractable xs

class PNubbed prow row | prow -> row

instance (PRowToRow prow row', Nub row' row) => PNubbed prow row

xExtractable
  :: forall @xs xsNub xsNubRL xcl xclRL
   . RowMRecordMap Rec''XCloneX xsNub xsNubRL Unit Identity xcl xclRL
  => PNubbed xs xsNub
  => XExtractable xs
xExtractable = js_xExtractable_mk $ unwrap (rowRec @Rec''XCloneX @xsNub unit)

foreign import js_xExtractable_union
  :: forall x1 x2 xu. XExtractable x1 -> XExtractable x2 -> XExtractable xu

xExtractable'union
  :: forall x1 @x2 x2n x2nRL x2c x2cRL xu
   . RowMRecordMap Rec''XCloneX x2n x2nRL Unit Identity x2c x2cRL
  => PNubbed x2 x2n
  => PUnionTo x1 xu x2
  -- => UnionTo x1 xu x2
  => XExtractable x1
  -> XExtractable xu
xExtractable'union cl1 = js_xExtractable_union (xExtractable @x2) cl1

xExtractFrom
  :: forall rt xc @x' @x
   . RunRt rt x
  => PUnionTo xc x x'
  -- => UnionTo xc x x'
  => XExtractable xc
  -> Run' rt x (XExtracted xc)
xExtractFrom cl = ctx'clone cl

xExtract
  :: forall rt @xc x' x xcNub xcNubRL xcl xclRL
   . RowMRecordMap Rec''XCloneX xcNub xcNubRL Unit Identity xcl xclRL
  => PUnionTo xc x x'
  -- => UnionTo xc x x'
  => PNubbed xc xcNub
  => RunRt rt x
  => Run' rt x (XExtracted xc)
xExtract = ctx'clone (xExtractable @xc)

-------------------------------------------------------------------

class XSym :: forall k1. k1 -> Symbol -> Constraint
class IsSymbol psym <= XSym p psym | p -> psym

newtype XAt :: forall k. k -> Type
newtype XAt p = XAt (Proxy p)

instance IsSymbol p => XSym (XAt p) p
else instance IsSymbol p => XSym p p

class ConsXSym
  :: forall k1 k2. k1 -> Symbol -> k2 -> PartialRow -> PartialRow -> Constraint
class
  ( XSym p psym
  , PConsSym psym v x' x
  ) <=
  ConsXSym p psym v x' x
  | p psym v x -> x'

instance (XSym p psym, PConsSym psym v x' x) => ConsXSym p psym v x' x

class XConsableEval
  :: forall k1 k2. k1 -> k2 -> PartialRow -> PartialRow -> Type -> Constraint
class XConsableEval xkspec xvspec x' x param | xkspec xvspec x' -> x param where
  xConsableEval :: forall a. RunRowMw x x' a a $-> param

instance
  ( PUnionRows xNew x' x
  , XMk (Record xNew) param
  ) =>
  XConsableEval (Record xNew) _xvspec x' x param where
  xConsableEval param m =
    unsafeRunEffM (xMkImpl @(Record xNew) param) >>= \v -> ctxR'runMerged v m
else instance
  ( XSym xkspec p
  , XMk v param
  ) =>
  XConsableEval xkspec v x (PCons p v x) param where
  xConsableEval param m =
    unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @p v m

type T'xEval :: forall k1 k2. (Type -> Type -> Type) -> k2 -> k1 -> Type
type T'xEval finT v p =
  forall x' x param a
   . XConsableEval p v x' x param
  => RunRowMw x x' a a (finT param)

xEval
  :: forall @ppp p @v @param x a
   . XMk v param
  => XSym ppp p
  => param
  -> RunRowMw (PCons p v x) x a a T'id
xEval param m =
  unsafeRunEffM (xMkImpl @v param) >>= \v -> ctxR'runAt @p v m

xEval_
  :: forall @ppp p @param @v x a
   . XMk v param
  => XSym ppp p
  => Def'Default param
  => RunRowMw (PCons p v x) x a a T'id
xEval_ m =
  unsafeRunEffM (xMkImpl @v defDefault) >>= \v -> ctxR'runAt @p v m

-------------------------------------------------------------------

type T'useDefault param res = Def'Default param => res

-------

type T'xRun :: forall k1 k2. (Type -> Type -> Type) -> k1 -> k2 -> Type
type T'xRun finT v p =
  forall x' x param frozen a
   . XConsableEval p v x' x param
  -- => XFreezable p x frozen
  => RunRowMw x x' a (a /\ frozen) (finT param)

xEval' :: forall @p @v. T'xEval (->) v p
xEval' = xConsableEval @p @v

xRun :: forall @p @v. T'xRun (->) v p
xRun param m =
  -- xEval' @p @v param $ m >>= \a -> xFreezableImpl @p <#> (/\) a
  pure $ unsafeCoerce unit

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
   . XConsableEval p v x' x param
  -- => XFreezable p x frozen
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
  :: forall k1 k2. k1 -> k2 -> PartialRow -> Type -> Type -> Constraint
class XMethod p tag x param result | p tag x -> param result where
  xCall :: RunFn x result ((->) param)

instance
  ( XInstFn tag value param result
  , ConstructBarlow'Get' p plns (Ctx x) value
  ) =>
  XMethod p tag x param result where
  xCall param =
    ctxR'askAtB @p @value <#> \v -> unsafePerformEffect (xInstFn @tag param v)

---------

type T'xRunR :: forall k. k -> Symbol -> Type
type T'xRunR p psym =
  forall r x a. XSym p psym => RunRowMw (PCons psym r x) x a a $-> r

xRunR :: forall @p psym. T'xRunR p psym
xRunR = ctxR'runAt @psym

type T'xRunRMerged =
  forall rt xNew x' x a
   . PUnionRows xNew x' x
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
   . XSym p psym
  => RunRowMw (PCons psym XPermit x) x a a T'id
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
