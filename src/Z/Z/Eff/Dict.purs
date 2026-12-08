module Z.Z.Eff.Dict
  ( Dict
  , Dict'T
  , DictStage'Const
  , DictStage'Eff
  , Eff'Dict
  , Eff'Writer(..)
  , XXDict
  , XXWriter
  , XDict
  , XWriter
  , dict'collect
  ) where

import Prelude

import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Tuple.Nested (type (/\), over1, (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core
  ( JsAny
  , T2'0
  , arr'concatMaybes
  , arr'range
  , arr'size
  , ffmap
  , may'_
  )
import Z.Z.Defaultable (class Generable, GDefault)
import Z.Z.Define.Default (class Def'Default)
import Z.Z.Define.Effect
  ( class Def'CloneM
  , class Def'FreezeM
  , class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , EffReader'RW
  , RWTag'R
  )
import Z.Z.Define.Generic (addAt, entriesAt, lookup, sizeAt)
import Z.Z.Define.Instance
  ( class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , DefL'AddAt
  , DefL'Assign
  , DefL'ClearAt
  , DefL'ConsAt
  , DefL'Delete
  , DefL'EntriesAt
  , DefL'Filter
  , DefL'HeadEntriesAt
  , DefL'HeadKeysAt
  , DefL'HeadSizeAt
  , DefL'Insert
  , DefL'Lookup
  , DefL'PushAt
  , DefL'SizeAt
  , instRWCallImpl
  , instRWGetImpl
  )
import Z.Z.Id
  ( class IdentP
  , class IdentP'ConsPartial
  , class IdentP'FullOrPartial
  , class IdentP'FullOrPartialEntry
  , IdentP'Full(..)
  , IdentP'Rest
  , _0
  , id'jsVal
  , ident'key
  , identP'consPartial
  , identP'els
  , identP'fullOrPartialKeys
  , identP'unwrapEntry
  )
import Z.Z.It
  ( class Collectable
  , class Concatable
  , class Iterable
  , Iterator
  , array
  , foldCat
  , forM
  , forM_
  , it'collect
  , it'filter
  , iter
  )
import Z.Z.Json.Decode (class XDecodeJson, xDecodeJson)
import Z.Z.Util (arr'first)
import Z.Z.X2.Export (XXType)

toInternal :: forall k. IdentP k => k -> Array { s :: String, k :: JsAny }
toInternal k = identP'els @k k <#> \i -> { s: ident'key i, k: id'jsVal i }

eff'dict'new :: forall @k @v. IdentP k => Effect (Eff'Dict k v)
eff'dict'new = js_dict_fresh toInternal

instance IdentP k => Def'MkM (Eff'Dict k v) Effect (Array (k /\ v)) where
  mkMImpl inits = do
    effDict <- eff'dict'new @k @v
    eff'dict'addAt _0 inits effDict
    pure effDict

instance IdentP k => Def'FreezeM (Eff'Dict k v) Effect (Dict k v) where
  freezeMImpl = eff'dict'freezeAt _0

--------------------

instance
  RWTag'CanWrite rw =>
  Def'RWMethod rw DefL'Insert (Eff'Dict k v) (k /\ v) (Effect Unit) where
  instRWCallImpl (k /\ v) = js_dict_insert k v

--------------------

fullEntriesAt
  :: forall @param ds it @k @v endOrRestK ent
   . IdentP k
  => Iterable it ent
  => IdentP'FullOrPartialEntry param k v endOrRestK ent
  => param
  -> it
  -> Dict'T ds k v
  -> Iterator (k /\ v)
fullEntriesAt param it _ = iter it <#> \ent ->
  identP'unwrapEntry @param @k @v param ent

eff'dict'addAt
  :: forall @param it @k @v endOrRestK ent
   . IdentP k
  => Iterable it ent
  => IdentP'FullOrPartialEntry param k v endOrRestK ent
  => param
  -> it
  -> Eff'Dict k v
  -> Effect Unit
eff'dict'addAt param it d = forM_ (fullEntriesAt param it d) \(k /\ v) -> do
  js_dict_insert k v d

instance
  ( IdentP k
  , Iterable it ent
  , IdentP'FullOrPartialEntry param k v endOrRestK ent
  , RWTag'CanWrite rw
  ) =>
  Def'RWMethod rw DefL'AddAt (Eff'Dict k v) (param /\ it) (Effect Unit) where
  instRWCallImpl (param /\ it) effD =
    eff'dict'addAt param it effD

instance
  ( IdentP k
  , IdentP'FullOrPartialEntry param k v endOrRestK v
  , RWTag'CanWrite rw
  ) =>
  Def'RWMethod rw DefL'ConsAt (Eff'Dict k v) (param /\ v) (Effect Unit) where
  instRWCallImpl (param /\ v) effD = eff'dict'addAt param [ v ] effD

instance
  ( IdentP k
  , IdentP'FullOrPartialEntry param k v (IdentP'Rest Int) (Int /\ v)
  , RWTag'CanWrite rw
  ) =>
  Def'RWMethod rw DefL'PushAt (Eff'Dict k v) (param /\ v) (Effect Unit) where
  instRWCallImpl (param /\ v) effD = do
    sizeAtParam <- instRWCallImpl @RWTag'R @DefL'SizeAt param effD
    eff'dict'addAt param [ sizeAtParam /\ v ] effD

instance
  ( IdentP k
  , RWTag'CanWrite rw
  ) =>
  Def'RWMethod rw DefL'Assign (Eff'Dict k v) (Dict k v) (Effect Unit) where
  instRWCallImpl d effD = do
    eff'dict'clearAt _0 effD
    eff'dict'addAt _0 d effD
    pure unit

--------------------

instance IdentP k => Iterable (Dict k v) (k /\ v) where
  iter = iter <<< entriesAt _0

instance IdentP k => Collectable Dict (k /\ v) (Dict k v) where
  collect it = unsafePerformEffect do
    effDict <- eff'dict'new @k @v
    eff'dict'addAt _0 it effDict
    pure (js_dict_freeze effDict)

instance
  ( IdentP k
  ) =>
  Functor (Dict k) where
  map :: forall a b. (a -> b) -> Dict k a -> Dict k b
  map f d = dict'collect $ ffmap f $ iter d

instance
  ( IdentP k
  ) =>
  Generable (Dict k v) GDefault (Dict k v) where
  mkGenerable = dict'collect []

instance IdentP k => Def'Default (Dict k v) where
  defDefault = dict'collect []

instance (IdentP k, XDecodeJson (k /\ v)) => XDecodeJson (Dict k v) where
  xDecodeJson json = do
    dict'collect <$> xDecodeJson @(Array (k /\ v)) json

instance (IdentP k, EncodeJson (k /\ v)) => EncodeJson (Dict k v) where
  encodeJson d = encodeJson $ array d

dict'collect
  :: forall it k v. IdentP k => Iterable it (k /\ v) => it -> Dict k v
dict'collect = it'collect @Dict

--------------------

type Dict'sel tsel k v = Dict'T (tsel DictStage'Eff DictStage'Const) k v

type DictRes'sel :: (Type -> Type -> Type) -> Type -> Type
type DictRes'sel tsel res = tsel (Effect res) res

instance
  ( IdentP k
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'Lookup (Eff'Dict k v) k (Effect (Maybe v)) where
  instRWCallImpl k d = arr'first <$> entriesAtImpl (IdentP'Full k) d

--------------------

entriesAtImpl
  :: forall @param @k v endOrRestK ent
   . IdentP'FullOrPartialEntry param k v endOrRestK ent
  => param
  -> Eff'Dict k v
  -> Effect (Array ent)
entriesAtImpl param d =
  js_dict_entriesAt over1 (/\) (identP'fullOrPartialKeys @param @k param) d

eff'dict'entriesAt
  :: forall @param @k @v restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => param
  -> Eff'Dict k v
  -> Effect (Array (restK /\ v))
eff'dict'entriesAt = entriesAtImpl @param @k

instance
  ( IdentP'FullOrPartial param k (IdentP'Rest restK)
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw
    DefL'EntriesAt
    (Eff'Dict k v)
    param
    (Effect (Array (restK /\ v))) where
  instRWCallImpl = eff'dict'entriesAt

--------------------

clearAtImpl
  :: forall @param @k v endOrRestK ent
   . IdentP'FullOrPartialEntry param k v endOrRestK ent
  => param
  -> Eff'Dict k v
  -> Effect Unit
clearAtImpl param d =
  js_dict_remove (identP'fullOrPartialKeys @param @k param) d

type T'dict'clearAt tsel param k v =
  forall restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => param
  -> Dict'sel tsel k v
  -> DictRes'sel tsel Unit

eff'dict'clearAt :: forall @param @k @v. T'dict'clearAt T2'0 param k v
eff'dict'clearAt = clearAtImpl @param @k

instance
  ( IdentP'FullOrPartial param k (IdentP'Rest restK)
  , RWTag'CanWrite rw
  ) =>
  Def'RWMethod rw DefL'ClearAt (Eff'Dict k v) param (Effect Unit) where
  instRWCallImpl = eff'dict'clearAt

type T'dict'remove tsel k v =
  k -> Dict'sel tsel k v -> DictRes'sel tsel Unit

eff'dict'remove :: forall @k @v. IdentP k => T'dict'remove T2'0 k v
eff'dict'remove k = clearAtImpl (IdentP'Full k)

instance
  ( IdentP k
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'Delete (Eff'Dict k v) k (Effect Unit) where
  instRWCallImpl = eff'dict'remove

--------------------

instance
  ( IdentP'FullOrPartial param k (IdentP'Rest (nextK /\ restK))
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw
    DefL'HeadKeysAt
    (Eff'Dict k v)
    param
    (Effect (Array nextK)) where
  instRWCallImpl param =
    js_dict_keysAt $ identP'fullOrPartialKeys @param @k param

--------------------

instance
  ( IdentP'ConsPartial param k nextK param2 restK
  , IdentP'FullOrPartialEntry param2 k v endOrRestK ent
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw
    DefL'HeadEntriesAt
    (Eff'Dict k v)
    param
    (Effect (Array (nextK /\ Array ent))) where
  instRWCallImpl param d = do
    headKeys <- instRWCallImpl @rw @DefL'HeadKeysAt param d
    forM headKeys \headKey -> do
      let param2 = identP'consPartial @param @k param headKey
      entries <- entriesAtImpl param2 d
      pure $ headKey /\ entries

--------------------

type T'dict'freezeAt tsel param k v =
  forall restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => IdentP restK
  => (param -> Dict'sel tsel k v -> DictRes'sel tsel (Dict restK v))

eff'dict'freezeAt :: forall @param @k @v. T'dict'freezeAt T2'0 param k v
eff'dict'freezeAt param d = dict'collect <$> eff'dict'entriesAt param d

--------------------

instance
  ( IdentP'FullOrPartial param k endOrRest
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'SizeAt (Eff'Dict k v) param (Effect Int) where
  instRWCallImpl param =
    js_dict_sizeAt $ identP'fullOrPartialKeys @param @k param

instance
  ( IdentP'FullOrPartial param k endOrRest
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'HeadSizeAt (Eff'Dict k v) param (Effect Int) where
  instRWCallImpl param =
    js_dict_headSizeAt $ identP'fullOrPartialKeys @param @k param

--------------------

foreign import data Dict'T :: Type -> Type -> Type -> Type

type Eff'Dict = Dict'T DictStage'Eff

type XDict :: Type -> Type -> Type
type XDict k v = EffReader'RW (Eff'Dict k v)

type XXDict :: Type -> Type -> XXType
type XXDict k v fx = fx (Array (k /\ v)) (XDict k v) (Dict k v)

type Dict = Dict'T DictStage'Const

dictWithChanges
  :: forall k v
   . IdentP k
  => Dict k v
  -> (Eff'Dict k v -> Effect Unit)
  -> Dict k v
dictWithChanges init doEdits = unsafePerformEffect do
  effD <- eff'dict'new
  eff'dict'addAt _0 init effD
  doEdits effD
  eff'dict'freezeAt _0 effD

instance
  ( Eq v
  , IdentP k
  ) =>
  Def'Method DefL'Insert (Dict k v) (k /\ v) (Dict k v) where
  instCallImpl (k /\ v) d =
    if lookup k d == Just v then d else dictWithChanges d $ js_dict_insert k v
else instance
  ( IdentP k
  , Eq v
  , Iterable it ent
  , IdentP'FullOrPartialEntry param k v endOrRestK ent
  ) =>
  Def'Method DefL'AddAt (Dict k v) (param /\ it) (Dict k v) where
  instCallImpl (param /\ it) d = res
    where
    isNew (k /\ v) = lookup k d /= Just v
    ents = array $ it'filter isNew $ fullEntriesAt param it d
    isSame = arr'size ents == 0
    addEnts effD = forM_ ents \(k /\ v) -> js_dict_insert k v effD
    res = if isSame then d else dictWithChanges d addEnts
else instance
  ( IdentP k
  , Eq v
  , IdentP'FullOrPartialEntry param k v endOrRestK v
  ) =>
  Def'Method DefL'ConsAt (Dict k v) (param /\ v) (Dict k v) where
  instCallImpl (param /\ v) d = addAt param [ v ] d
else instance
  ( IdentP k
  , Eq v
  , IdentP'FullOrPartialEntry param k v (IdentP'Rest Int) (Int /\ v)
  ) =>
  Def'Method DefL'PushAt (Dict k v) (param /\ v) (Dict k v) where
  instCallImpl (param /\ v) d = addAt param [ sizeAt param d /\ v ] d
else instance IdentP k => Def'Method DefL'Delete (Dict k v) k (Dict k v) where
  instCallImpl k d =
    may'_ d (\_ -> dictWithChanges d $ eff'dict'remove k) $ lookup k d
else instance
  ( IdentP k
  , IdentP'FullOrPartial param k (IdentP'Rest restK)
  ) =>
  Def'Method DefL'ClearAt (Dict k v) param (Dict k v) where
  instCallImpl param d =
    if sizeAt param d == 0 then d
    else dictWithChanges d $ eff'dict'clearAt param
else instance
  ( IdentP k
  ) =>
  Def'Method DefL'Filter (Dict k v) (k /\ v -> Boolean) (Dict k v) where
  instCallImpl pred d = dict'collect $ it'filter pred d
else instance
  ( Def'RWMethod RWTag'R method (Eff'Dict k v) param (Effect res)
  ) =>
  Def'Method method (Dict k v) param res where
  instCallImpl param value = unsafePerformEffect
    $ instRWCallImpl @RWTag'R @method @(Eff'Dict k v) param
    $ unsafeCoerce value

instance
  ( Def'RWProperty RWTag'R property (Eff'Dict k v) (Effect res)
  ) =>
  Def'Property property (Dict k v) res where
  instGetImpl value = unsafePerformEffect
    $ instRWGetImpl @RWTag'R @property @(Eff'Dict k v)
    $ unsafeCoerce value

foreign import data DictStage'Eff :: Type

foreign import data DictStage'Const :: Type

foreign import js_dict_fresh
  :: forall k v
   . (k -> Array { s :: String, k :: JsAny })
  -> Effect (Eff'Dict k v)

foreign import js_dict_freeze :: forall k v. Eff'Dict k v -> Dict k v

foreign import js_dict_entriesAt
  :: forall tl tl' tr k v ent
   . ((tl -> tl') -> tl /\ tr -> tl' /\ tr)
  -> (tl -> tr -> tl /\ tr)
  -> Array String
  -> Eff'Dict k v
  -> Effect (Array ent)

foreign import js_dict_sizeAt
  :: forall k v. Array String -> Eff'Dict k v -> Effect Int

foreign import js_dict_headSizeAt
  :: forall k v. Array String -> Eff'Dict k v -> Effect Int

foreign import js_dict_keysAt
  :: forall k v nextK. Array String -> Eff'Dict k v -> Effect (Array nextK)

foreign import js_dict_insert
  :: forall k v. k -> v -> Eff'Dict k v -> Effect Unit

foreign import js_dict_remove
  :: forall k v. Array String -> Eff'Dict k v -> Effect Unit

newtype Eff'Writer w = Eff'Writer (Eff'Dict Int w)

type XWriter :: Type -> Type
type XWriter w = EffReader'RW (Eff'Writer w)

type XXWriter :: Type -> XXType
type XXWriter w fx = fx Unit (XWriter w) w

derive instance Newtype (Eff'Writer w) _

instance Concatable w => Def'MkM (Eff'Writer w) Effect Unit where
  mkMImpl _ = wrap <$> eff'dict'new @Int @w

instance Concatable w => Def'FreezeM (Eff'Writer w) Effect w where
  freezeMImpl effW = do
    let effD = unwrap effW
    size <- instRWCallImpl @RWTag'R @DefL'SizeAt _0 effD
    ws <- arr'concatMaybes <$> forM (arr'range 0 size) \i ->
      instRWCallImpl @RWTag'R @DefL'Lookup i effD
    pure $ foldCat ws

instance Concatable w => Def'CloneM (Eff'Writer w) Effect where
  cloneMImpl _ = wrap <$> eff'dict'new @Int @w

instance
  ( Def'RWProperty rw property (Eff'Dict Int w) res
  ) =>
  Def'RWProperty rw property (Eff'Writer w) res where
  instRWGetImpl = instRWGetImpl @rw @property <<< unwrap

instance
  ( Def'RWMethod rw method (Eff'Dict Int w) param res
  ) =>
  Def'RWMethod rw method (Eff'Writer w) param res where
  instRWCallImpl param = instRWCallImpl @rw @method param <<< unwrap