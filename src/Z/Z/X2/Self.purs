module Z.Z.X2.Self
  ( XSelf
  , XSelf'
  , Xself
  , xSelfExtract
  ) where

import Z.Z.X2.UtilPrelude

import Z.Z.X2.Core (Rec''XCloneX, xExtractable'union, xExtractable'unionTo)

type Xself = "_'x'self"

type XSelf' x xRest = (_'x'self :: XExtractable x | xRest)

type XSelf_ x = XSelf' x ()

type XSelf x = XSelf' x x

xSelfExtract
  :: forall rt x @xPlus xFull xPlusNub xPlusNubRL xCl xClRL
   . RunRt rt x
  -- => UnionTo x xFull xPlus
  -- => UnionTo xFull xFull ()
  -- => UnionTo (XSelf x) (XSelf' x xFull) xPlus
  -- => UnionTo (XSelf' x xFull) (XSelf' x xFull) ()
  => Union xPlus (XSelf x) (XSelf' x xFull)
  => Union () (XSelf' x xFull) (XSelf' x xFull)
  => RowMRecordMap Rec''XCloneX xPlusNub xPlusNubRL Unit Identity xCl xClRL
  => Nub xPlus xPlusNub
  => RunRt rt (XSelf' x xFull)
  => Run' rt (XSelf' x xFull) (XExtracted (XSelf' x xFull))
xSelfExtract = do
  ex <- xExtractable'union @xPlus
    <$> xExtractable'union @(XSelf_ x)
    <$> ctxR'askAt @Xself
  ctx'clone ex

{-

xSelfExtract
  :: forall rt x @xPlus xFull -- ' xPlusNub xPlusNubRL xCl xClRL
   . RunRt rt x
  -- => UnionTo x xFull xPlus
  -- => UnionTo xFull xFull ()
  -- => UnionTo (XSelf x) (XSelf' x xFull) xPlus
  -- => UnionTo (XSelf' x xFull) (XSelf' x xFull) ()
  => Union_To x (XSelf' x xFull) xPlus
  -- => Union xPlus (XSelf x) (XSelf' x xFull)
  => Union () (XSelf' x xFull) (XSelf' x xFull)
  -- => RowMRecordMap Rec''XCloneX xPlusNub xPlusNubRL Unit Identity xCl xClRL
  -- => Nub xPlus xPlusNub
  => RunRt rt (XSelf' x xFull)
  => Run' rt (XSelf' x xFull) (XExtracted (XSelf' x xFull))
xSelfExtract = do
  ex <- xExtractableUnionTo @x @(XSelf' x xFull)
    <$> ctxR'askAt @"_'x'self"
  ctx'clone ex
-}