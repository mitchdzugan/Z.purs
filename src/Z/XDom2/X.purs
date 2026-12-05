module Z.XDom2.X
  ( AttrW'
  , XXAttrW
  , X'AttrW
  , attrW'addAttr
  , attrW'addClassname
  , attrW'addStyle
  , attrW'exec
  , attrW'resetClassnames
  , attrW'resetStyles
  , attrW'run
  ) where

import Z.XDom2.InternalPrelude

import Z.XDom2.Internal (ElProps)

------------------------------------------------------------

type XXAttrW fx =
  { cn :: XXWriter (Array String) fx
  , styles :: XXDict String String fx
  , attrs :: XXDict String JsAny fx
  }

type X'AttrW = XXAttrW XXx

type P'AttrW = XXAttrW XXResult

type AttrW' x = (attrW :: X'AttrW | x)

attrW'run :: forall x a. Run (AttrW' x) a -> Run x (a /\ ElProps)
attrW'run m = ffmap attrW'results $ xRun_ @"attrW" @X'AttrW m

attrW'exec :: forall x. Run (AttrW' x) Unit -> Run x ElProps
attrW'exec m = attrW'run m <#> snd

attrW'resetClassnames :: forall x. Run (AttrW' x) Unit
attrW'resetClassnames = clear @"attrW.cn"

attrW'resetStyles :: forall x. Run (AttrW' x) Unit
attrW'resetStyles = clear @"attrW.styles"

attrW'addAttr :: forall x. String -> JsAny -> Run (AttrW' x) Unit
attrW'addAttr = insert @"attrW.attrs"

attrW'addClassname :: forall x. String -> Run (AttrW' x) Unit
attrW'addClassname s = push @"attrW.cn" [ s ]

attrW'addStyle :: forall x. String -> String -> Run (AttrW' x) Unit
attrW'addStyle = insert @"attrW.styles"

------------------------------------------------------------

attrW'results :: P'AttrW -> ElProps
attrW'results { cn, styles, attrs } = obj'collect allAttrs
  where
  fullCn = str'joinWith " " cn
  cnAttrs = if fullCn == "" then [] else [ "className" /\ jsAny fullCn ]
  objStyle = jsAny $ obj'collect styles
  styleAttrs = if size styles == 0 then [] else [ "style" /\ objStyle ]
  attrAttrs = array attrs
  allAttrs = arr'concat [ attrAttrs, styleAttrs, cnAttrs ]