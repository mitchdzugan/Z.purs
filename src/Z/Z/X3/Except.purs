module Z.Z.X3.Except where

import Z.Z.X3.UtilPrelude

import Z.Z.PartialRow (PCons, PartialRow)
import Z.Z.X3.Core (class ConsXSym, class XSym)

class ConsCtxE
  :: forall k. k -> Symbol -> Type -> PartialRow -> PartialRow -> Constraint
class
  ( ConsXSym p psym (Ctx'Except e) x' x
  ) <=
  ConsCtxE p psym e x' x

instance
  ( ConsXSym p psym (Ctx'Except e) x' x
  ) =>
  ConsCtxE p psym e x' x

class ConsCtx2E
  :: forall k
   . k
  -> Symbol
  -> Type
  -> Type
  -> PartialRow
  -> PartialRow
  -> PartialRow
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
  -> PartialRow
  -> PartialRow
  -> PartialRow
  -> PartialRow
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
  forall x a
   . XSym p psym
  => RunRowMw (PCons psym (Ctx'Except e) x) x a (Either e a) T'id

xTry :: forall @p @e psym. T'xTry psym e p
xTry = ctxE'runAt @psym

xThrow :: forall @p psym x' x e a. ConsCtxE p psym e x' x => RunFn x a $-> e
xThrow e = ctxR'askAt @psym <#> unsafePerformEffect <<< ctxExc'throw e

_xThrow :: forall @p psym x' x e. ConsCtxE p psym e x' x => RunFn x Unit $-> e
_xThrow = xThrow @p

{-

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
  forall psym x
   . XSym p psym
  => RunRowMw x (PCons psym (Ctx'Except (ShortcircuitVal a)) x) a a T'id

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

-}