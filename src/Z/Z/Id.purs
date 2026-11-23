module Z.Z.Id
  ( IdV
  , IdVF(..)
  , IdentP'End
  , IdentP'EndOrRest
  , IdentP'EndOrRest'End
  , IdentP'EndOrRest'Rest
  , IdentP'Full(..)
  , IdentP'Hole
  , IdentP'Rest
  , Idented(..)
  , _0
  , class IdentP
  , class IdentP'ConsPartial
  , class IdentP'EntryImpl
  , class IdentP'FullOrPartial
  , class IdentP'FullOrPartialEntry
  , class IdentP'Partial
  , class Identable
  , class IsId
  , id'bytes
  , id'bytesImpl
  , id'char
  , id'jsVal
  , id'key
  , id'keyImpl
  , id'of
  , id'via
  , ident'bytes
  , ident'get
  , ident'key
  , ident'uuid
  , identP'completeFullOrPartial
  , identP'completePartial
  , identP'consPartial
  , identP'els
  , identP'entry
  , identP'entry'endOrRest
  , identP'entry'val
  , identP'fullOrPartialIds
  , identP'fullOrPartialKeys
  , identP'partialIds
  , identP'rest
  , identP'unwrapEntry
  , idented'id
  , idented'mk
  , idented'v
  ) where

import Prelude

import Data.ByteString (fromByte)
import Data.Char (toCharCode)
import Data.String.CodeUnits (singleton)
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core (JsAny, arr'concat, jsAny)
import Z.Z.Ext as Z
import Z.Z.String (str'joinWith)

foreign import js_bytesOfInt :: (Int -> Z.Byte) -> Int -> Array Z.Byte
foreign import js_bytesOfString :: (Int -> Z.Byte) -> String -> Array Z.Byte
foreign import js_keyOfByteInts :: Array Int -> String

byte'ofChar :: Char -> Z.Byte
byte'ofChar = Z.byte <<< toCharCode

newtype IdVF a = IdVF
  { id'char :: a -> Char
  , id'keyImpl :: a -> String
  , id'bytesImpl :: a -> Array Z.Byte
  , v :: a
  }

derive instance Z.Newtype (IdVF a) _

type IdV = Z.Exists IdVF

id'of :: forall i. IsId i => i -> IdV
id'of v = Z.mkExists $ IdVF { id'char, id'keyImpl, id'bytesImpl, v }

id'via :: forall t. Identable t => t -> IdV
id'via v = Z.mkExists $ IdVF
  { id'char: id'char <<< ident'get
  , id'keyImpl: id'keyImpl <<< ident'get
  , id'bytesImpl: id'bytesImpl <<< ident'get
  , v
  }

id'jsVal :: IdV -> JsAny
id'jsVal = Z.runExists (jsAny <<< _.v <<< Z.unwrap)

class IsId a where
  id'char :: a -> Char
  id'keyImpl :: a -> String
  id'bytesImpl :: a -> Array Z.Byte

instance IsId IdV where
  id'char = Z.runExists handleIdVF
    where
    handleIdVF :: forall a. IdVF a -> Char
    handleIdVF (IdVF e) = e.id'char e.v
  id'keyImpl = Z.runExists handleIdVF
    where
    handleIdVF :: forall a. IdVF a -> String
    handleIdVF (IdVF e) = e.id'keyImpl e.v
  id'bytesImpl = Z.runExists handleIdVF
    where
    handleIdVF :: forall a. IdVF a -> Array Z.Byte
    handleIdVF (IdVF e) = e.id'bytesImpl e.v

instance IsId Unit where
  id'char _ = 'u'
  id'keyImpl _ = ""
  id'bytesImpl _ = []

instance IsId Boolean where
  id'char true = 't'
  id'char _ = 'f'
  id'keyImpl _ = ""
  id'bytesImpl _ = []

instance IsId Int where
  id'char _ = 'i'
  id'keyImpl = show
  id'bytesImpl i =
    if i >= 0 && i < 100 then js_bytesOfString Z.byte $ show i
    else js_bytesOfInt Z.byte i

instance IsId String where
  id'char _ = 's'
  id'keyImpl = identity
  id'bytesImpl = js_bytesOfString Z.byte

instance IsId Number where
  id'char _ = 'n'
  id'keyImpl = show
  id'bytesImpl = js_bytesOfString Z.byte <<< show

instance IsId t => IsId (Z.Maybe t) where
  id'char Z.Nothing = '_'
  id'char _ = 'j'
  id'keyImpl (Z.Just v) = id'key v
  id'keyImpl _ = ""
  id'bytesImpl (Z.Just v) = id'bytes v
  id'bytesImpl _ = []

instance (IsId l, IsId r) => IsId (l Z./\ r) where
  id'char _ = 'p'
  id'keyImpl (l Z./\ r) = id'key l <> id'key r
  id'bytesImpl (l Z./\ r) = id'bytes l <> id'bytes r

instance IsId (Array Z.Byte) where
  id'char _ = 'b'
  id'keyImpl = key'ofBytes
  id'bytesImpl = identity
else instance (IsId t) => IsId (Array t) where
  id'char _ = 'a'
  id'keyImpl = str'joinWith "" <<< map id'key
  id'bytesImpl = arr'concat <<< map id'bytes

id'key :: forall i. IsId i => i -> String
id'key i = singleton (id'char i) <> id'keyImpl i

id'bytes :: forall i. IsId i => i -> Array Z.Byte
id'bytes i = [ byte'ofChar $ id'char i ] <> id'bytesImpl i

class Identable t where
  ident'get :: t -> IdV

instance Identable IdV where
  ident'get = identity

instance Identable Unit where
  ident'get = id'of

instance Identable Boolean where
  ident'get = id'of

instance Identable Int where
  ident'get = id'of

instance Identable String where
  ident'get = id'of

instance Identable Number where
  ident'get = id'of

instance Identable t => Identable (Z.Maybe t) where
  ident'get = id'of <<< map ident'get

instance (Identable l, Identable r) => Identable (l Z./\ r) where
  ident'get (l Z./\ r) = id'of $ ident'get l Z./\ ident'get r

instance Identable (Array Z.Byte) where
  ident'get = id'of
else instance (Identable t) => Identable (Array t) where
  ident'get = id'of <<< map ident'get

instance Identable (Idented v) where
  ident'get (Idented (id Z./\ _)) = id

ident'key :: forall i. Identable i => i -> String
ident'key = id'key <<< ident'get

ident'bytes :: forall i. Identable i => i -> Array Z.Byte
ident'bytes = id'bytes <<< ident'get

key'ofBytes :: Array Z.Byte -> String
key'ofBytes = js_keyOfByteInts <<< map fromByte

ident'uuid :: forall i. Identable i => i -> String
ident'uuid = key'ofBytes <<< ident'bytes

newtype Idented v = Idented (IdV Z./\ v)

derive instance Z.Newtype (Idented v) _

idented'mk :: forall id v. IsId id => id -> v -> Idented v
idented'mk id v = Idented $ id'of id Z./\ v

idented'v :: forall v. Idented v -> v
idented'v (Idented (_ Z./\ v)) = v

idented'id :: forall v. Idented v -> IdV
idented'id (Idented (id Z./\ _)) = id

---------------------------------------------------------------------

class IdentP :: Type -> Constraint
class IdentP t where
  identP'els :: t -> Array IdV

instance (Identable tl, IdentP tr) => IdentP (tl Z./\ tr) where
  identP'els (tl Z./\ tr) = [ id'via tl ] <> identP'els tr
else instance Identable t => IdentP t where
  identP'els i = [ id'via i ]

newtype IdentP'Hole = IdentP'Hole (Z.Proxy Unit)

_0 :: IdentP'Hole
_0 = IdentP'Hole Z.Proxy

class IdentP'Partial :: Type -> Type -> Type -> Constraint
class IdentP'Partial param k restK | param k -> restK where
  identP'partialIds :: param -> Array IdV
  identP'completePartial :: param -> restK -> k

instance IdentP'Partial IdentP'Hole k k where
  identP'partialIds _ = []
  identP'completePartial _ = identity

instance
  ( IdentP'Partial paramr kr restKr
  , IdentP paraml
  ) =>
  IdentP'Partial (paraml Z./\ paramr) (paraml Z./\ kr) restKr where
  identP'partialIds (pl Z./\ pr) =
    identP'els pl <> identP'partialIds @paramr @kr pr
  identP'completePartial (pl Z./\ pr) restKr =
    pl Z./\ identP'completePartial pr restKr

class
  ( IdentP'Partial param1 k (restKhead Z./\ restKtail)
  , IdentP'Partial param2 k restKtail
  ) <=
  IdentP'ConsPartial param1 k restKhead param2 restKtail
  | param1 k -> restKhead param2 restKtail where
  identP'consPartial :: param1 -> restKhead -> param2

instance
  ( IdentP'Partial IdentP'Hole k (restKhead Z./\ restKtail)
  , IdentP'Partial (restKhead Z./\ IdentP'Hole) k restKtail
  ) =>
  IdentP'ConsPartial IdentP'Hole
    k
    restKhead
    (restKhead Z./\ IdentP'Hole)
    restKtail where
  identP'consPartial hole restKhead = restKhead Z./\ hole

instance
  ( IdentP'Partial (paraml Z./\ paramr) (kl Z./\ kr) (restKhead Z./\ restKtail)
  , IdentP'Partial (paraml Z./\ param2r) (kl Z./\ kr) restKtail
  , IdentP'ConsPartial paramr kr restKhead param2r restKtail
  ) =>
  IdentP'ConsPartial (paraml Z./\ paramr)
    (kl Z./\ kr)
    restKhead
    (paraml Z./\ param2r)
    restKtail where
  identP'consPartial (pl Z./\ pr) restKhead =
    pl Z./\ identP'consPartial @paramr @kr pr restKhead

class IdentP'FullOrPartial :: Type -> Type -> Type -> Constraint
class IdentP'FullOrPartial param k endOrRestK | param k -> endOrRestK where
  identP'fullOrPartialIds :: param -> Array IdV
  identP'completeFullOrPartial :: param -> endOrRestK -> k

instance IdentP k => IdentP'FullOrPartial (IdentP'Full k) k IdentP'End where
  identP'fullOrPartialIds = identP'els <<< Z.unwrap
  identP'completeFullOrPartial k _ = Z.unwrap k
else instance
  IdentP'Partial param k restK =>
  IdentP'FullOrPartial param k (IdentP'Rest restK) where
  identP'fullOrPartialIds = identP'partialIds @param @k
  identP'completeFullOrPartial k restK =
    identP'completePartial k (identP'rest restK)

identP'fullOrPartialKeys
  :: forall @param @k restK
   . IdentP'FullOrPartial param k restK
  => param
  -> Array String
identP'fullOrPartialKeys = map ident'key <<< identP'fullOrPartialIds @param @k

newtype IdentP'Full k = IdentP'Full k

derive instance Z.Newtype (IdentP'Full k) _

foreign import data IdentP'EndOrRest :: Type -> Type
foreign import data IdentP'EndOrRest'End :: Type
foreign import data IdentP'EndOrRest'Rest :: Type -> Type
type IdentP'End = IdentP'EndOrRest IdentP'EndOrRest'End
type IdentP'Rest rest = IdentP'EndOrRest (IdentP'EndOrRest'Rest rest)

identP'rest :: forall rest. IdentP'Rest rest -> rest
identP'rest = unsafeCoerce

class IdentP'EntryImpl endOrRest v entry | endOrRest v -> entry where
  identP'entry :: endOrRest -> v -> entry
  identP'entry'val :: entry -> v
  identP'entry'endOrRest :: entry -> endOrRest

instance IdentP'EntryImpl IdentP'End v v where
  identP'entry _ = identity
  identP'entry'val = identity
  identP'entry'endOrRest _ = unsafeCoerce unit

instance IdentP'EntryImpl (IdentP'Rest k) v (k Z./\ v) where
  identP'entry k v = identP'rest k Z./\ v
  identP'entry'val = Z.snd
  identP'entry'endOrRest = unsafeCoerce <<< Z.fst

class
  ( IdentP'FullOrPartial param k endOrRestK
  , IdentP'EntryImpl endOrRestK v entry
  ) <=
  IdentP'FullOrPartialEntry param k v endOrRestK entry
  | param k v -> endOrRestK entry where
  -- identP'entry2'mk :: param -> k -> v -> entry
  identP'unwrapEntry :: param -> entry -> k Z./\ v

instance
  ( IdentP'FullOrPartial param k endOrRestK
  , IdentP'EntryImpl endOrRestK v entry
  ) =>
  IdentP'FullOrPartialEntry param k v endOrRestK entry where
  identP'unwrapEntry param ent = k Z./\ v
    where
    endOrRest = identP'entry'endOrRest @endOrRestK @v ent
    k = identP'completeFullOrPartial param endOrRest
    v = identP'entry'val @endOrRestK ent