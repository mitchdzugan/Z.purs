module Z.Z.It
  ( Iterator
  , Object'Els
  , array
  , class Collectable
  , class Concatable
  , class Iterable
  , class Iterable'KV
  , collM
  , collSomeM
  , collect
  , entries
  , foldCat
  , forM
  , forM_
  , it'collect
  , it'concat
  , it'constantly
  , it'drop
  , it'empty
  , it'filter
  , it'fold
  , it'forM
  , it'forM_
  , it'intercalate
  , it'maximum
  , it'maximumWith
  , it'minimum
  , it'minimumWith
  , it'preface
  , it'process
  , it'process_
  , it'range
  , it'reduce
  , it'slice
  , it'some
  , it'sum
  , it'sumBy
  , it'take
  , it'takeWhile
  , it'withInd
  , iter
  , keys
  , list'collect
  , mapM
  , mapM_
  , may'collect
  , obj'collect
  , objEls'collect
  , reduce
  , reduceM
  , vals
  ) where

import Prelude

import Control.Monad.Rec.Class (class MonadRec, Step(..), tailRecM)
import Data.Array as Arr
import Data.Either (Either(..), note)
import Data.Identity (Identity(..))
import Data.List as L
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap, wrap)
import Data.Tuple (fst, snd, uncurry)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Unsafe (unsafePerformEffect)
import Foreign.Object (Object)
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core
  ( class LazyVal
  , T'comp
  , arr'concatMaybes
  , eOr'_
  , im
  , lz
  , may'_
  , may'or
  )
import Z.Z.Eff.Array
  ( Eff'PartialArray
  , eff'array'cons
  , eff'array'empty
  , eff'array'getPartial
  )

foreign import data Iterator :: Type -> Type

foreign import data Raw'Iterator :: Type -> Type

foreign import data Obj'Entry :: Type -> Type

instance Functor Iterator where
  map = js_it_map

class Iterable it el | it -> el where
  iter :: it -> Iterator el

instance Iterable (Iterator el) el where
  iter = identity

instance Iterable (Array el) el where
  iter = js_it_ofArray

instance Iterable (el /\ el) el where
  iter (l /\ r) = js_it_ofArray [ l, r ]

instance Iterable (Object el) el where
  iter obj = js_it_ofObj (/\) obj <#> snd

instance Iterable (L.List el) el where
  iter = js_it_ofList useList

type T'useList a =
  Effect Unit
  -> (a -> L.List a -> Effect Unit)
  -> (L.List a -> Effect Unit)

type T'useJust a = (a -> Effect Unit) -> Maybe a -> Effect Unit

useList :: forall a. T'useList a
useList _ useCons (L.Cons head tail) = useCons head tail
useList useNil _ _ = useNil

useJust :: forall a. T'useJust a
useJust useV (Just v) = useV v
useJust _ _ = pure unit

class Iterable'KV it k v | it -> k v where
  entries :: it -> Iterator (k /\ v)

instance Iterable'KV (Array a) Int a where
  entries = it'withInd
else instance Iterable'KV (L.List a) Int a where
  entries = iterator'withInd <<< js_it_ofList useList
else instance Iterable'KV (Object a) String a where
  entries = js_it_ofObj (/\)
else instance Iterable'KV (Iterator (k /\ v)) k v where
  entries = identity
else instance Iterable'KV (Iterator a) Int a where
  entries = iterator'withInd
else instance Iterable it (k /\ v) => Iterable'KV it k v where
  entries = iter

keys :: forall it k v. Iterable'KV it k v => it -> Iterator k
keys it = entries it <#> fst

vals :: forall it k v. Iterable'KV it k v => it -> Iterator v
vals it = entries it <#> snd

class Collectable :: forall k. k -> Type -> Type -> Constraint
class Collectable coll el full where
  collect :: Iterator el -> full

instance Collectable Array a (Array a) where
  collect = js_it_toArray

instance Collectable Maybe a (Maybe a) where
  collect it = Arr.index (js_it_toArray $ it'take 1 it) 0

instance Collectable Object (String /\ a) (Object a) where
  collect = js_it_toObj <<< map (uncurry js_obj_entry)

foreign import data Object'Els :: Type

instance Collectable Object'Els (String /\ a) (Object (a /\ Array a)) where
  collect = js_it_toObjEls (/\) snd <<< map (uncurry js_obj_entry)

instance Collectable L.List a (L.List a) where
  collect = L.reverse <<< it'reduce (flip L.Cons) L.Nil

rawIt'start :: Iterator ~> T'comp Effect Raw'Iterator
rawIt'start = unsafeCoerce

rawIt'next :: Raw'Iterator ~> T'comp Effect Maybe
rawIt'next rawIt = js_rawIt_next rawIt <#> \r ->
  if r.done then Nothing else Just r.value

rawIt'process
  :: forall m carry el res
   . MonadRec m
  => (carry -> el -> m (Either carry res))
  -> (carry -> m res)
  -> carry
  -> Raw'Iterator el
  -> m res
rawIt'process onEl onDone init rawIt = tailRecM loop (Left init)
  where
  loop resOr_ = eOr'_ loopStep (pure <<< Done) resOr_
  loopStep carry = may'_
    (lz \_ -> Done <$> onDone carry)
    (\el -> onEl carry el <#> eOr'_ (Loop <<< Left) Done)
    (unsafePerformEffect $ rawIt'next rawIt)

it'process
  :: forall it m carry el res
   . MonadRec m
  => Iterable it el
  => (carry -> el -> m (Either carry res))
  -> (carry -> m res)
  -> carry
  -> it
  -> m res
it'process onEl onDone init it = do
  rawIt'process onEl onDone init
    (unsafePerformEffect $ rawIt'start $ iter it)

it'process_
  :: forall it m el res
   . MonadRec m
  => Iterable it el
  => (el -> m (Maybe res))
  -> (m res)
  -> it
  -> m res
it'process_ onEl onDone =
  it'process (\_ el -> note unit <$> onEl el) (const onDone) unit

it'forM_
  :: forall it m el
   . MonadRec m
  => Iterable it el
  => it
  -> (el -> m Unit)
  -> m Unit
it'forM_ it f = it'process (\_ el -> Left <$> f el) pure unit it

it'forM
  :: forall it m el a
   . MonadRec m
  => Iterable it el
  => it
  -> (el -> m a)
  -> m (Array a)
it'forM it f = do
  partial <- pure unit <#> \_ -> unsafePerformEffect eff'array'empty
  let cons a = unsafePerformEffect (eff'array'cons a partial <#> Left)
  let impl fLoop fDone = it'process fLoop fDone unit it
  impl
    (\_ el -> f el <#> cons)
    (\_ -> pure $ js_arrayPartial_complete $ eff'array'getPartial partial)

it'reduce :: forall it a b. Iterable it a => (b -> a -> b) -> b -> it -> b
it'reduce f s = unwrap <<< it'process (\c a -> wrap $ Left $ f c a) Identity s

it'sum :: forall it a. Iterable it a => Semiring a => it -> a
it'sum = it'reduce (+) zero

it'sumBy :: forall it b a. Iterable it b => Semiring a => (b -> a) -> it -> a
it'sumBy f it = it'sum $ iter it <#> f

it'takeWhile :: forall it a. Iterable it a => (a -> Boolean) -> it -> Iterator a
it'takeWhile pred it = js_it_takeWhile pred $ iter it

it'filter :: forall it a. Iterable it a => (a -> Boolean) -> it -> Iterator a
it'filter pred it =
  it'some $ iter it <#> \v -> if pred v then Just v else Nothing

it'take :: forall it a. Iterable it a => Int -> it -> Iterator a
it'take count it = it'withInd it # it'takeWhile ((>=) count <<< fst) <#> snd

it'drop :: forall it a. Iterable it a => Int -> it -> Iterator a
it'drop count it = it'withInd it # it'filter ((<) count <<< fst) <#> snd

it'slice :: forall it a. Iterable it a => Int -> Int -> it -> Iterator a
it'slice drop take it = it'drop drop $ it'take take it

it'concat
  :: forall itO itI a. Iterable itI a => Iterable itO itI => itO -> Iterator a
it'concat itO = js_it_concat $ iter itO <#> iter

it'preface
  :: forall it a. Iterable it a => a -> it -> Iterator a
it'preface v it = js_it_preface v $ iter it

it'extremeWith
  :: forall it b a
   . Iterable it b
  => Ord a
  => (a -> a -> Boolean)
  -> (b -> a)
  -> it
  -> Maybe b
it'extremeWith isMoreExtreme f it = it'reduce onEl Nothing it <#> fst
  where
  onEl best@(Just (_ /\ bestVal)) currEl = do
    let currVal = f currEl
    if isMoreExtreme currVal bestVal then Just (currEl /\ currVal) else best
  onEl _ currEl = Just (currEl /\ f currEl)

it'maximumWith
  :: forall it b a
   . Iterable it b
  => Ord a
  => (b -> a)
  -> it
  -> Maybe b
it'maximumWith = it'extremeWith (>)

it'minimumWith
  :: forall it b a
   . Iterable it b
  => Ord a
  => (b -> a)
  -> it
  -> Maybe b
it'minimumWith = it'extremeWith (<)

it'maximum
  :: forall it a
   . Iterable it a
  => Ord a
  => it
  -> Maybe a
it'maximum = it'maximumWith identity

it'minimum
  :: forall it a
   . Iterable it a
  => Ord a
  => (it -> Maybe a)
it'minimum = it'minimumWith identity

it'fold
  :: forall it m
   . Iterable it m
  => Monoid m
  => (it -> m)
it'fold = it'reduce (<>) mempty

it'intercalate
  :: forall it m
   . Iterable it m
  => Monoid m
  => LazyVal m m
  => (m -> it -> m)
it'intercalate inter = may'or (im mempty) <<< flip it'reduce Nothing \acc el ->
  Just $ may'_ el (\els -> els <> inter <> el) acc

it'some :: forall it el. Iterable it (Maybe el) => it -> Iterator el
it'some it = js_it_takeSome useJust $ iter it

iterator'withInd :: forall el. Iterator el -> Iterator (Int /\ el)
iterator'withInd = js_it_withInd (/\)

it'withInd :: forall it el. Iterable it el => it -> Iterator (Int /\ el)
it'withInd = iterator'withInd <<< iter

it'collect
  :: forall @tag it el full
   . Iterable it el
  => Collectable tag el full
  => it
  -> full
it'collect = collect @tag <<< iter

it'empty :: forall a. Iterator a
it'empty = js_it_empty

it'constantly :: forall a. a -> Iterator a
it'constantly = js_it_constantly

it'range :: Int -> Int -> Iterator Int
it'range start end = it'constantly unit
  # it'withInd
  # map fst
  # map ((+) start)
  # it'takeWhile ((>) end)

array :: forall it el. Iterable it el => it -> Array el
array = it'collect @Array

may'collect :: forall it el. Iterable it el => it -> Maybe el
may'collect = it'collect @Maybe

obj'collect :: forall it el. Iterable it (String /\ el) => it -> Object el
obj'collect = it'collect @Object

objEls'collect
  :: forall it el. Iterable it (String /\ el) => it -> Object (el /\ Array el)
objEls'collect = it'collect @Object'Els

list'collect :: forall it el. Iterable it el => it -> L.List el
list'collect = it'collect @L.List

-------------------------------------------------------------------------------

mapM
  :: forall it m el a
   . MonadRec m
  => Iterable it el
  => (el -> m a)
  -> it
  -> m (Array a)
mapM = flip it'forM

forM
  :: forall it m el a
   . MonadRec m
  => Iterable it el
  => it
  -> (el -> m a)
  -> m (Array a)
forM = it'forM

mapM_
  :: forall it m el
   . MonadRec m
  => Iterable it el
  => (el -> m Unit)
  -> it
  -> m Unit
mapM_ = flip it'forM_

forM_
  :: forall it m el
   . MonadRec m
  => Iterable it el
  => it
  -> (el -> m Unit)
  -> m Unit
forM_ = it'forM_

type T'collectM :: forall k. k -> Type -> Type -> Type
type T'collectM tag b coll =
  forall it m a
   . MonadRec m
  => Iterable it a
  => Collectable tag b coll
  => it
  -> (a -> m b)
  -> m coll

collM :: forall @tag b coll. T'collectM tag b coll
collM it f = it'collect @tag <$> it'forM it f

type T'collectSomeM :: forall k. k -> Type -> Type -> Type
type T'collectSomeM tag b coll =
  forall it m a
   . MonadRec m
  => Iterable it a
  => Collectable tag b coll
  => it
  -> (a -> m (Maybe b))
  -> m coll

collSomeM
  :: forall @tag it coll m a b
   . MonadRec m
  => Iterable it a
  => Collectable tag b coll
  => it
  -> (a -> m (Maybe b))
  -> m coll
collSomeM it f = it'collect @tag <$> arr'concatMaybes <$> it'forM it f

reduce
  :: forall it el b
   . Iterable it el
  => (b -> el -> b)
  -> b
  -> it
  -> b
reduce = it'reduce

reduceM
  :: forall m it el b
   . MonadRec m
  => Iterable it el
  => (b -> el -> m b)
  -> b
  -> it
  -> m b
reduceM f s = it'process (\c a -> Left <$> f c a) pure s

-------------------------------------------------------------------------------

foreign import js_it_ofArray :: forall a. Array a -> Iterator a

foreign import js_it_ofList :: forall a. T'useList a -> L.List a -> Iterator a

foreign import js_it_takeSome
  :: forall a. T'useJust a -> Iterator (Maybe a) -> Iterator a

foreign import js_it_ofObj
  :: forall a
   . ((String -> a -> String /\ a) -> Object a -> Iterator (String /\ a))

foreign import js_it_takeWhile
  :: forall a. (a -> Boolean) -> Iterator a -> Iterator a

foreign import js_it_concat :: forall a. Iterator (Iterator a) -> Iterator a

foreign import js_it_preface :: forall a. a -> Iterator a -> Iterator a

foreign import js_it_map :: forall a b. (a -> b) -> Iterator a -> Iterator b

foreign import js_it_withInd
  :: forall a. (Int -> a -> Int /\ a) -> Iterator a -> Iterator (Int /\ a)

foreign import js_rawIt_next
  :: forall a. Raw'Iterator a -> Effect { value :: a, done :: Boolean }

foreign import js_it_toArray :: forall a. Iterator a -> Array a

foreign import js_it_toObj :: forall a. Iterator (Obj'Entry a) -> Object a

foreign import js_it_empty :: forall a. Iterator a

foreign import js_it_constantly :: forall a. a -> Iterator a

foreign import js_it_toObjEls
  :: forall a
   . (a -> Array a -> a /\ Array a)
  -> (a /\ Array a -> Array a)
  -> Iterator (Obj'Entry a)
  -> Object (a /\ Array a)

foreign import js_obj_entry :: forall a. String -> a -> Obj'Entry a

js_arrayPartial_complete :: forall a. Eff'PartialArray a -> Array a
js_arrayPartial_complete = unsafeCoerce

class Concatable w where
  foldCat :: Array w -> w

instance Concatable (Array a) where
  foldCat arr2d = array $ it'concat arr2d
else instance Concatable (Iterator a) where
  foldCat = it'concat
else instance Monoid w => Concatable w where
  foldCat = it'fold