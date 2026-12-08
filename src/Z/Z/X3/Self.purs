module Z.Z.X3.Self
  ( XSelf
  , XSelf'
  , Xself
  , xSelfExtract
  ) where

import Z.Z.X3.UtilPrelude

import Z.Z.PartialRow (class PConsSym, class PUnionTo, PCons, PNil)
import Z.Z.X3.Core (class PNubbed, Rec''XCloneX, xExtractable'union)

type Xself = "_'x'self"

type XSelf' x xRest = PCons Xself (XExtractable x) xRest

type XSelf_ x = XSelf' x PNil

type XSelf x = XSelf' x x

xSelfExtract
  :: forall rt x' x @xPlus xFull xPlusNub xPlusNubRL xCl xClRL
   . PUnionTo x xFull xPlus
  => RowMRecordMap Rec''XCloneX xPlusNub xPlusNubRL Unit Identity xCl xClRL
  => PNubbed (PCons Xself (XExtractable x) xPlus) xPlusNub
  => RunRt rt (XSelf' x xFull)
  => PConsSym Xself (XExtractable x) x' (XSelf' x xFull)
  => Run' rt (XSelf' x xFull) (XExtracted (XSelf' x xFull))
xSelfExtract = do
  ex <- identity
    <$> xExtractable'union @(PCons Xself (XExtractable x) xPlus)
    <$> ctxR'askAt @Xself
  ctx'clone ex
