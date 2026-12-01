module Z.XDom.X
  ( AttrW'
  , G'AttrW
  , X'AttrW
  , attrW'addAttr
  , attrW'addClassname
  , attrW'addStyle
  , attrW'exec
  , attrW'resetClassnames
  , attrW'resetStyles
  , attrW'run
  ) where

import Z.Prelude

import Unsafe.Coerce (unsafeCoerce)
import Z.XDom.Preact (ElProps)
import Z.Z.Define.Default (defDefault)
import Z.Z.Define.Instance (size)
import Z.Z.Define.X.Index
  ( class XFreeze
  , XFrozen
  , XX
  , xClear
  , xClearAt
  , xCons
  , xInsert
  , xPush
  , xRun_
  )
import Z.Z.Eff.Dict (Dict, RDict, RWriter, XDict, XWriter, dict'collect)
import Z.Z.X.Core (class X'Results'R'Eff)

------------------------------------------------------------

type G'AttrW tsel =
  { cn :: RWriter tsel (Array String)
  , styles :: RDict tsel String String
  , attrs :: RDict tsel String JsAny
  }

type X'AttrW = G'AttrW XX

type P'AttrW = G'AttrW XFrozen

type AttrW' x = (attrW :: X'AttrW | x)

attrW'run :: forall x a. Run (AttrW' x) a -> Run x (a /\ ElProps)
attrW'run m =
  pure
    ( unsafeCoerce unit /\ attrW'results
        { cn: [], styles: dict'collect [], attrs: dict'collect [] }
    )

-- ffmap attrW'results $ xRun_ @"attrW" @X'AttrW m

attrW'exec :: forall x. Run (AttrW' x) Unit -> Run x ElProps
attrW'exec m = attrW'run m <#> snd

attrW'resetClassnames :: forall x. Run (AttrW' x) Unit
attrW'resetClassnames = pure unit -- xClear @"attrW.cn"

attrW'resetStyles :: forall x. Run (AttrW' x) Unit
attrW'resetStyles = pure unit -- xClear @"attrW.styles"

attrW'addAttr :: forall x. String -> JsAny -> Run (AttrW' x) Unit
attrW'addAttr = \_ _ -> pure unit -- xInsert @"attrW.attrs"

attrW'addClassname :: forall x. String -> Run (AttrW' x) Unit
attrW'addClassname s = pure unit -- xPush @"attrW.cn" [ s ]

attrW'addStyle :: forall x. String -> String -> Run (AttrW' x) Unit
attrW'addStyle = \_ _ -> pure unit -- xInsert @"attrW.styles"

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