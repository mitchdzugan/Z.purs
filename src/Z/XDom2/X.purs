module Z.XDom2.X
  ( XAttrW'
  , XXAttrW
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
import Z.Z.X2.Core (XRecord)

------------------------------------------------------------

type XXAttrW fx =
  { cn :: XXWriter (Array String) fx
  , styles :: XXDict String String fx
  , attrs :: XXDict String JsAny fx
  }

type XAttrW' = XRecord
  ( cn :: XWriter (Array String)
  , styles :: XDict String String
  , attrs :: XDict String JsAny
  )

type XAttrW x = (attrW :: XAttrW' | x)

attrW'run :: forall x a. Run (XAttrW x) a -> Run x (a /\ ElProps)
attrW'run m = ffmap attrW'results $ xRun_ @"attrW" m

attrW'exec :: forall x. Run (XAttrW x) Unit -> Run x ElProps
attrW'exec m = attrW'run m <#> snd

attrW'resetClassnames :: forall x. Run (XAttrW x) Unit
attrW'resetClassnames = clear @"attrW!cn"

attrW'resetStyles :: forall x. Run (XAttrW x) Unit
attrW'resetStyles = clear @"attrW!styles"

attrW'addAttr :: forall x. String -> JsAny -> Run (XAttrW x) Unit
attrW'addAttr = insert @"attrW!attrs"

attrW'addClassname :: forall x. String -> Run (XAttrW x) Unit
attrW'addClassname s = push @"attrW!cn" [ s ]

attrW'addStyle :: forall x. String -> String -> Run (XAttrW x) Unit
attrW'addStyle = insert @"attrW!styles"

------------------------------------------------------------

attrW'results :: XXAttrW XXResult -> ElProps
attrW'results { cn, styles, attrs } = obj'collect allAttrs
  where
  fullCn = str'joinWith " " cn
  cnAttrs = if fullCn == "" then [] else [ "className" /\ jsAny fullCn ]
  objStyle = jsAny $ obj'collect styles
  styleAttrs = if size styles == 0 then [] else [ "style" /\ objStyle ]
  attrAttrs = array attrs
  allAttrs = arr'concat [ attrAttrs, styleAttrs, cnAttrs ]