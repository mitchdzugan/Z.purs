module Z.Z.Eff.Dict
  ( Dict
  , Dict'T
  , DictStage'Const
  , DictStage'Eff
  , Eff'Dict
  , XDict
  , dict'addDim
  , dict'collect
  , dict'entriesAt
  , dict'headEntriesAt
  , dict'headKeysAt
  , dict'headSizeAt
  , dict'keysAt
  , dict'log
  , dict'lookup
  , dict'sizeAt
  , dict'subDictAt
  , dict'valsAt
  , eff'dict'addAt
  , eff'dict'clearAt
  , eff'dict'entriesAt
  , eff'dict'freezeAt
  , eff'dict'headEntriesAt
  , eff'dict'headKeysAt
  , eff'dict'headSizeAt
  , eff'dict'insert
  , eff'dict'keysAt
  , eff'dict'lookup
  , eff'dict'new
  , eff'dict'remove
  , eff'dict'sizeAt
  , eff'dict'valsAt
  ) where

import Prelude

import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Maybe (Maybe)
import Data.Tuple (fst, snd)
import Data.Tuple.Nested (type (/\), over1, (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core (JsAny, T2'0, T2'1, ffmap)
import Z.Z.Defaultable (class Generable, GDefault)
import Z.Z.Define.Instance
  ( class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , DefL'AddAt
  , DefL'ClearAt
  , DefL'EntriesAt
  , DefL'HeadEntriesAt
  , DefL'HeadKeysAt
  , DefL'HeadSizeAt
  , DefL'Insert
  , DefL'Lookup
  , DefL'Remove
  , DefL'SizeAt
  , instRWCallImpl
  , instRWGetImpl
  )
import Z.Z.Define.X
  ( class Def'MkM
  , class RWTag'CanRead
  , class RWTag'CanWrite
  , DefL'Assign
  , DefL'Freeze
  , EffReader
  , EffReader'RW
  , RWTag'R
  )
import Z.Z.Id
  ( class IdentP
  , class IdentP'ConsPartial
  , class IdentP'FullOrPartial
  , class IdentP'FullOrPartialEntry
  , IdentP'Full(..)
  , IdentP'Hole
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
  , class Iterable
  , arr'collect
  , forM
  , forM_
  , it'collect
  , iterable'mk
  )
import Z.Z.Json.Decode (class XDecodeJson, xDecodeJson)
import Z.Z.Util (arr'first)

toInternal :: forall k. IdentP k => k -> Array { s :: String, k :: JsAny }
toInternal k = identP'els @k k <#> \i -> { s: ident'key i, k: id'jsVal i }

eff'dict'new :: forall @k @v. IdentP k => Effect (Eff'Dict k v)
eff'dict'new = js_dict_fresh toInternal

instance IdentP k => Def'MkM (Eff'Dict k v) Effect (Array (k /\ v)) where
  mkMImpl inits = do
    effDict <- eff'dict'new @k @v
    eff'dict'addAt _0 inits effDict
    pure effDict

--------------------

eff'dict'insert :: forall @k @v. k -> v -> Eff'Dict k v -> Effect Unit
eff'dict'insert = js_dict_insert

instance
  RWTag'CanWrite rw =>
  Def'RWMethod rw DefL'Insert (Eff'Dict k v) (k /\ v) (Effect Unit) where
  instRWCallImpl (k /\ v) = eff'dict'insert k v

--------------------

eff'dict'addAt
  :: forall @param it @k @v endOrRestK ent
   . IdentP k
  => Iterable it ent
  => IdentP'FullOrPartialEntry param k v endOrRestK ent
  => param
  -> it
  -> Eff'Dict k v
  -> Effect Unit
eff'dict'addAt param it d = forM_ it \ent -> do
  let k /\ v = identP'unwrapEntry @param @k @v param ent
  eff'dict'insert k v d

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
  , RWTag'CanWrite rw
  ) =>
  Def'RWMethod rw DefL'Assign (Eff'Dict k v) (Dict k v) (Effect Unit) where
  instRWCallImpl d effD = do
    eff'dict'clearAt _0 effD
    eff'dict'addAt _0 d effD
    pure unit

--------------------

instance
  ( IdentP k
  ) =>
  Iterable (Dict k v) (k /\ v) where
  iterable'mk = iterable'mk <<< dict'entriesAt @IdentP'Hole @k _0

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
  map f d = dict'collect $ ffmap f $ iterable'mk d

instance
  ( IdentP k
  ) =>
  Generable (Dict k v) GDefault (Dict k v) where
  mkGenerable = dict'collect []

instance (IdentP k, XDecodeJson (k /\ v)) => XDecodeJson (Dict k v) where
  xDecodeJson json = do
    dict'collect <$> xDecodeJson @(Array (k /\ v)) json

instance (IdentP k, EncodeJson (k /\ v)) => EncodeJson (Dict k v) where
  encodeJson d = encodeJson $ arr'collect d

dict'collect
  :: forall it k v. IdentP k => Iterable it (k /\ v) => it -> Dict k v
dict'collect = it'collect @Dict

--------------------

type Dict'sel tsel k v = Dict'T (tsel DictStage'Eff DictStage'Const) k v

type DictRes'sel :: (Type -> Type -> Type) -> Type -> Type
type DictRes'sel tsel res = tsel (Effect res) res

type T'dict'lookup tsel k v =
  IdentP k => k -> Dict'sel tsel k v -> DictRes'sel tsel (Maybe v)

eff'dict'lookup :: forall k v. T'dict'lookup T2'0 k v
eff'dict'lookup k d = arr'first <$> entriesAtImpl (IdentP'Full k) d

dict'lookup :: forall k v. T'dict'lookup T2'1 k v
dict'lookup k = dict'adaptQuery (eff'dict'lookup k)

instance
  ( IdentP k
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'Lookup (Eff'Dict k v) k (Effect (Maybe v)) where
  instRWCallImpl = eff'dict'lookup

--------------------

entriesAtImpl
  :: forall @param @k v endOrRestK ent
   . IdentP'FullOrPartialEntry param k v endOrRestK ent
  => param
  -> Eff'Dict k v
  -> Effect (Array ent)
entriesAtImpl param d =
  js_dict_entriesAt over1 (/\) (identP'fullOrPartialKeys @param @k param) d

type T'dict'entriesAt tsel param k v =
  forall restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => param
  -> Dict'sel tsel k v
  -> DictRes'sel tsel (Array (restK /\ v))

eff'dict'entriesAt :: forall @param @k @v. T'dict'entriesAt T2'0 param k v
eff'dict'entriesAt = entriesAtImpl @param @k

dict'entriesAt :: forall @param @k @v. T'dict'entriesAt T2'1 param k v
dict'entriesAt param = dict'adaptQuery (eff'dict'entriesAt param)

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
  Def'RWMethod rw DefL'Remove (Eff'Dict k v) k (Effect Unit) where
  instRWCallImpl = eff'dict'remove

--------------------

type T'dict'keysAt tsel param k v =
  forall restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => param
  -> Dict'sel tsel k v
  -> DictRes'sel tsel (Array restK)

eff'dict'keysAt :: forall @param @k @v. T'dict'keysAt T2'0 param k v
eff'dict'keysAt param d = map fst <$> eff'dict'entriesAt @param @k @v param d

dict'keysAt :: forall @param @k @v. T'dict'keysAt T2'1 param k v
dict'keysAt param = dict'adaptQuery (eff'dict'keysAt param)

--------------------

type T'dict'valsAt tsel param k v =
  forall restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => param
  -> Dict'sel tsel k v
  -> DictRes'sel tsel (Array v)

eff'dict'valsAt :: forall @param @k @v. T'dict'valsAt T2'0 param k v
eff'dict'valsAt param d = map snd <$> eff'dict'entriesAt @param @k @v param d

dict'valsAt :: forall @param @k @v. T'dict'valsAt T2'1 param k v
dict'valsAt param = dict'adaptQuery (eff'dict'valsAt param)

--------------------

type T'dict'headKeysAt tsel param k v =
  forall nextK restK
   . IdentP'FullOrPartial param k (IdentP'Rest (nextK /\ restK))
  => (param -> Dict'sel tsel k v -> DictRes'sel tsel (Array nextK))

eff'dict'headKeysAt :: forall @param @k @v. T'dict'headKeysAt T2'0 param k v
eff'dict'headKeysAt param =
  js_dict_keysAt $ identP'fullOrPartialKeys @param @k param

dict'headKeysAt :: forall @param @k @v. T'dict'headKeysAt T2'1 param k v
dict'headKeysAt param = dict'adaptQuery (eff'dict'headKeysAt param)

instance
  ( IdentP'FullOrPartial param k (IdentP'Rest (nextK /\ restK))
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw
    DefL'HeadKeysAt
    (Eff'Dict k v)
    param
    (Effect (Array nextK)) where
  instRWCallImpl = eff'dict'headKeysAt

--------------------

type T'dict'headEntriesAt tsel param k v =
  forall endOrRestK ent nextK restK param2
   . IdentP'ConsPartial param k nextK param2 restK
  => IdentP'FullOrPartialEntry param2 k v endOrRestK ent
  => param
  -> Dict'sel tsel k v
  -> DictRes'sel tsel (Array (nextK /\ Array ent))

eff'dict'headEntriesAt
  :: forall @param @k @v. T'dict'headEntriesAt T2'0 param k v
eff'dict'headEntriesAt param d = do
  headKeys <- eff'dict'headKeysAt param d
  forM headKeys \headKey -> do
    let param2 = identP'consPartial @param @k param headKey
    entries <- entriesAtImpl param2 d
    pure $ headKey /\ entries

dict'headEntriesAt :: forall @param @k @v. T'dict'headEntriesAt T2'1 param k v
dict'headEntriesAt param = dict'adaptQuery
  (eff'dict'headEntriesAt @param @k @v param)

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
  instRWCallImpl = eff'dict'headEntriesAt

--------------------

type T'dict'freezeAt tsel param k v =
  forall restK
   . IdentP'FullOrPartial param k (IdentP'Rest restK)
  => IdentP restK
  => (param -> Dict'sel tsel k v -> DictRes'sel tsel (Dict restK v))

eff'dict'freezeAt :: forall @param @k @v. T'dict'freezeAt T2'0 param k v
eff'dict'freezeAt param d = dict'collect <$> eff'dict'entriesAt param d

dict'subDictAt :: forall @param @k @v. T'dict'freezeAt T2'1 param k v
dict'subDictAt param = dict'adaptQuery (eff'dict'freezeAt param)

dict'addDim
  :: forall @k1 @k2 @v
   . IdentP k1
  => IdentP k2
  => IdentP'FullOrPartial k1 (k1 /\ k2) (IdentP'Rest k2)
  => Dict (k1 /\ k2) v
  -> Dict k1 (Dict k2 v)
dict'addDim dIn = dict'collect $ dict'headKeysAt _0 dIn <#> \k ->
  k /\ dict'subDictAt k dIn

instance
  ( IdentP k
  , RWTag'CanRead rw
  ) =>
  Def'RWProperty rw DefL'Freeze (Eff'Dict k v) (Effect (Dict k v)) where
  instRWGetImpl = eff'dict'freezeAt _0

--------------------

type T'dict'sizeAt tsel param k v =
  forall endOrRest
   . IdentP'FullOrPartial param k endOrRest
  => (param -> Dict'sel tsel k v -> tsel (Effect Int) Int)

eff'dict'sizeAt :: forall @param @k @v. T'dict'sizeAt T2'0 param k v
eff'dict'sizeAt param =
  js_dict_sizeAt $ identP'fullOrPartialKeys @param @k param

dict'sizeAt :: forall @param @k @v. T'dict'sizeAt T2'1 param k v
dict'sizeAt param = dict'adaptQuery (eff'dict'sizeAt param)

instance
  ( IdentP'FullOrPartial param k endOrRest
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'SizeAt (Eff'Dict k v) param (Effect Int) where
  instRWCallImpl = eff'dict'sizeAt

eff'dict'headSizeAt :: forall @param @k @v. T'dict'sizeAt T2'0 param k v
eff'dict'headSizeAt param =
  js_dict_headSizeAt $ identP'fullOrPartialKeys @param @k param

dict'headSizeAt :: forall @param @k @v. T'dict'sizeAt T2'1 param k v
dict'headSizeAt param = dict'adaptQuery (eff'dict'sizeAt param)

instance
  ( IdentP'FullOrPartial param k endOrRest
  , RWTag'CanRead rw
  ) =>
  Def'RWMethod rw DefL'HeadSizeAt (Eff'Dict k v) param (Effect Int) where
  instRWCallImpl = eff'dict'headSizeAt

--------------------

dict'adaptQuery :: forall k v a. (Eff'Dict k v -> Effect a) -> Dict k v -> a
dict'adaptQuery q d = unsafePerformEffect (q (unsafeCoerce d))

dict'log :: forall ds k v. Dict'T ds k v -> Effect Unit
dict'log = js_dict_log

--------------------

foreign import data Dict'T :: Type -> Type -> Type -> Type

type Eff'Dict = Dict'T DictStage'Eff

type XDict :: Type -> Type -> Type
type XDict k v = EffReader'RW (Eff'Dict k v)

type Dict = Dict'T DictStage'Const

instance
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

foreign import js_dict_log :: forall ds k v. Dict'T ds k v -> Effect Unit
