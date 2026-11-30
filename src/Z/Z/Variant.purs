module Z.Z.Variant
  ( Var''Encode
  , Var''Key
  , Var''Shown
  , class IsVariant
  , fromVariant
  , toVariant
  , var'case_
  , var'default
  , var'encode
  , var'inj
  , var'key
  , var'match
  , var'on
  , var'show
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Variant (class VariantMatchCases, Variant, inj, match)
import Data.Variant as Var
import Prim.Row (class Union)
import Prim.RowList as RL
import Type.Proxy (Proxy(..))
import Z.Z.Core (class ConsSymbol)
import Z.Z.Row (class RowHandler, RowOn, rowOn)

foreign import data Var''Shown :: Symbol -> Type -> Row Type -> Type
foreign import data Var''Encode :: Symbol -> Type -> Row Type -> Type
foreign import data Var''Key :: Symbol -> Type -> Row Type -> Type

class IsVariant t v | t -> v where
  toVariant :: t -> Variant v
  fromVariant :: Variant v -> t

instance IsVariant (Variant v) v where
  toVariant = identity
  fromVariant = identity
else instance (Newtype t (Variant v)) => IsVariant t v where
  toVariant = unwrap
  fromVariant = wrap

var'inj :: forall t v' v @l a. ConsSymbol l a v' v => IsVariant t v => a -> t
var'inj = fromVariant @t <<< inj (Proxy @l)

var'match
  :: forall t rl r r1 r2 b
   . RL.RowToList r rl
  => VariantMatchCases rl r1 b
  => Union r1 () r2
  => IsVariant t r2
  => (Record r -> t -> b)
var'match r = match r <<< toVariant @t

var'default :: forall a r t. IsVariant t r => a -> t -> a
var'default defVal = Var.default defVal <<< toVariant @t

var'case_ :: forall a t. IsVariant t () => t -> a
var'case_ = Var.case_ <<< toVariant @t

var'on
  :: forall @sym t a b r1 r2
   . ConsSymbol sym a r1 r2
  => IsVariant t r2
  => ((a -> b) -> (Variant r1 -> b) -> t -> b)
var'on f rest = Var.on (Proxy @sym) f rest <<< toVariant @t

instance IsSymbol p => RowHandler (Var''Key p v row) v String where
  handleRow _ = reflectSymbol (Proxy @p)

instance Show v => RowHandler (Var''Shown p v row) v String where
  handleRow = show

instance
  ( IsSymbol p
  , EncodeJson v
  ) =>
  RowHandler (Var''Encode p v row) v Json where
  handleRow v = encodeJson { at: reflectSymbol (Proxy @p), inj: v }

type T'RowOn :: forall k. k -> Type -> Row Type -> Type -> Type
type T'RowOn tag v r res = IsVariant v r => RowOn tag r res (v -> res)

var'encode :: forall @from fromRow. T'RowOn Var''Encode from fromRow Json
var'encode v = rowOn @Var''Encode (toVariant v)

var'key :: forall @from fromRow. T'RowOn Var''Key from fromRow String
var'key v = rowOn @Var''Key (toVariant v)

var'show
  :: forall @v r
   . IsVariant v r
  => RowOn Var''Shown r String (RowOn Var''Key r String (v -> String))
var'show v = "Var@" <> rowOn @Var''Key @r (toVariant v) <> "[= "
  <> (rowOn @Var''Shown @r (toVariant v) <> " =]")
