module Z.XDom3.Core where

import Z.XDom3.InternalPrelude

import Record.Unsafe (unsafeSet)
import Z.XDom3.Internal
  ( ElProps
  , ReactEl
  , js_renderArray
  , js_renderFragment
  , js_withKey
  , js_withRef
  , js_withState
  )
import Z.XDom3.X (XAttrW')
import Z.Z.PartialRow (class PConsSym, class PUnionTo, PCons)
import Z.Z.Run3 (XExtractable, ctx'contract, ctxS'runFrom)
import Z.Z.X.Method (x'add)
import Z.Z.X3.Core
  ( class PNubbed
  , Rec''XCloneX
  , XPermit(..)
  , xExtractFrom
  , xExtractable'union
  )
import Z.Z.X3.Self (xSelfExtract)

type XDomElW' = XWriter (Array ReactEl)

type XDomEffPermit x = (_domEff :: XPermit | x)

type XDomPermit x = (_dom :: XPermit | x)

newtype XDomX dx = XDomX (Record dx)

type XeffDomEff = "_'x'effDomEff"
type XeffDom = "_'x'effDom"
type XdomR = "_'x'domR"
type XdomElW = "_'x'domElW"
type XdomAttrW = "_'x'domAttrW"

type XMDomF domEffPermit domPermit elW attrW dx x = T'id
  $ PCons XeffDomEff domEffPermit
  $ PCons XeffDom domPermit
  $ PCons XdomR dx
  $ PCons XdomElW elW
  $ PCons XdomAttrW attrW
  $ x

type XMDom' domEffPermit domPermit elW attrW dx x x' =
  XSelf' x $ XMDomF domEffPermit domPermit elW attrW dx x'

type XMDom domEffPermit domPermit elW attrW dx x =
  XMDom' domEffPermit domPermit elW attrW dx x x

type MDom dx x = MDomG Unit XPermit XDomElW' Unit (XDomX dx) x

type MDomG' domEffPermit domPermit elW attrW dx x x' =
  RunS (XMDom' domEffPermit domPermit elW attrW dx x x')

type MDomG domEffPermit domPermit elW attrW dx x =
  RunS (XMDom domEffPermit domPermit elW attrW dx x)

type MDomEl dx x = MDomG Unit XPermit Unit XAttrW' (XDomX dx) x

------------------------------

--renderM :: forall dx x. Self dx x -> MDom dx x Unit -> Array ReactEl
--renderM self m = evalSelf self $ xExec_ @"_domW" @(XWriter (Array ReactEl)) m

--renderMEl :: forall dx x. Self dx x -> MDom dx x Unit -> ReactEl
--renderMEl self = js_renderFragment <<< renderM self

------------------------------

dom'getRenderEls
  :: forall domEffPermit domPermit attrW dx x
   . XClone attrW
  => XClone dx
  => XClone domEffPermit
  => XClone domPermit
  => MDomG domEffPermit domPermit XDomElW' attrW dx x
       (MDomG domEffPermit domPermit XDomElW' attrW dx x Unit -> Array ReactEl)
dom'getRenderEls = (\xe m -> ctxS'runFrom xe $ dom'interceptChildren m) <$>
  xSelfExtract

dom'getRenderEl :: forall dx x. MDom dx x (MDom dx x Unit -> ReactEl)
dom'getRenderEl = dom'getRenderEls <##> js_renderFragment

dom'interceptChildren
  :: forall domEffPermit domPermit attrW dx x
   . RunS (XMDom domEffPermit domPermit XDomElW' attrW dx x) Unit
  -> RunS (XMDom domEffPermit domPermit XDomElW' attrW dx x) (Array ReactEl)
dom'interceptChildren m =
  xExec_ @XdomElW @(XWriter (Array ReactEl)) (ctx'contract @XdomElW m)

dom'updateSelf
  :: forall x'' x' @x xRest a rt
   . RunRt rt (XSelf' x' xRest)
  => RunRt rt (XSelf' x (XSelf' x' xRest))
  => RunRt rt (XSelf' x xRest)
  => PConsSym Xself (XExtractable x) x'' (XSelf' x xRest)
  => PConsSym Xself (XExtractable x') x'' (XSelf' x' xRest)
  => XExtractable x
  -> Run' rt (XSelf' x xRest) a
  -> Run' rt (XSelf' x' xRest) a
dom'updateSelf ex m = xRunR @Xself ex $ ctx'contract @Xself m

dom'withKey :: forall dx x. String -> MDom dx x Unit -> MDom dx x Unit
dom'withKey k m =
  dom'interceptChildren m >>= say @XdomElW <<< js_withKey k <<<
    js_renderFragment

dom'array :: forall dx x. MDom dx x Unit -> MDom dx x Unit
dom'array m = dom'interceptChildren m >>= say @XdomElW <<< js_renderArray

dom'withNewRef
  :: forall dx x s
   . s
  -> (Eff'At XeffDom s -> (s -> Eff'At XeffDom Unit) -> MDom dx x Unit)
  -> MDom dx x Unit
dom'withNewRef initalState fm = do
  renderEls <- dom'getRenderEls
  say @XdomElW $ js_withRef (renderFn renderEls) initalState
  where
  renderFn renderEls s ss = renderEls $ fm (eff'tag @XeffDom s) (w ss)
  w ss s = eff'tag @XeffDom $ ss s

dom'withNewState
  :: forall dx x s
   . s
  -> (s -> (s -> Eff'At XeffDomEff Unit) -> MDom dx x Unit)
  -> MDom dx x Unit
dom'withNewState initalState fm = do
  renderEls <- dom'getRenderEls
  say @XdomElW $ js_withState (renderFn renderEls) initalState
  where
  renderFn renderEls s ss = renderEls $ fm s (w ss)
  w ss s = eff'tag @XeffDomEff $ ss s

dom'withAdapter
  :: forall domEffPermit domPermit elW attrW dx @xNew xNewNub xNewNubRL xCl
       xClRL x' x ret
   . PUnionTo x' x xNew
  => RowMRecordMap Rec''XCloneX xNewNub xNewNubRL Unit Identity xCl xClRL
  => PNubbed xNew xNewNub
  => ( forall a
        . MDomG domEffPermit domPermit elW attrW dx x a
       -> MDomG' domEffPermit domPermit elW attrW dx x x' a
     )
  -> MDomG domEffPermit domPermit elW attrW dx x ret
  -> MDomG domEffPermit domPermit elW attrW dx x' ret
dom'withAdapter fm m = do
  ex <- ctxR'askAt @Xself <#> xExtractable'union @xNew
  dom'updateSelf ex $ fm m

