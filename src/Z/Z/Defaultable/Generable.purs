module Z.Z.Defaultable.Generable
  ( G1
  , G2
  , GDefault
  , GEffDefault
  , Int'Default0(..)
  , Int'Default1(..)
  , Rec''GDefault
  , class G2OrDefault
  , class GOrDefault
  , class Generable
  , g
  , g'
  , g1
  , g2
  , mkGenerable
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Identity (Identity(..))
import Data.List (List(..))
import Data.Maybe as May
import Data.Newtype (class Newtype, unwrap)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Type.Proxy (Proxy(..))
import Z.Z.Row (class Row'Mk, class Row'Mker, row'mker)

data G2 :: forall @k1 @k2. k1 -> k2 -> Type
data G2 t1 t2 = G2

data G1 :: forall @k1. k1 -> Type
data G1 t1 = G1

foreign import data GDefault :: Type

foreign import data GEffDefault :: Type

----------------------------------

class GOrDefault :: forall @k1 @k2 @k3. k1 -> k2 -> k3 -> Constraint
class GOrDefault s i o | s i -> o

instance GOrDefault s GDefault s

instance GOrDefault s (G1 GDefault) s
else instance GOrDefault s (G1 t1) t1

instance GOrDefault s (G2 GDefault _t2) s
else instance GOrDefault s (G2 t1 _t2) t1

----------------------------------

class G2OrDefault :: forall @k1 @k2 @k3. k1 -> k2 -> k3 -> Constraint
class G2OrDefault s i o | s i -> o

instance G2OrDefault s GDefault s
instance G2OrDefault s (G1 _t1) s
instance G2OrDefault s (G2 _t1 GDefault) s
else instance G2OrDefault s (G2 _t1 t2) t2

----------------------------------

class Generable :: forall @k1 @k2. k1 -> k2 -> Type -> Constraint
class Generable tag gspec v | tag gspec -> v where
  mkGenerable :: v

instance Generable String _gdesc String where
  mkGenerable = ""

instance Generable Unit _gdesc Unit where
  mkGenerable = unit

instance Generable (Array a) _gdesc (Array a) where
  mkGenerable = []

instance Generable (May.Maybe a) _gdesc (May.Maybe a) where
  mkGenerable = May.Nothing

instance Generable (List a) _gdesc (List a) where
  mkGenerable = Nil

instance Generable (Proxy a) _gdesc (Proxy a) where
  mkGenerable = Proxy

instance Generable a GDefault a => Generable (Identity a) _gdesc (Identity a) where
  mkGenerable = Identity $ mkGenerable @a @GDefault

instance Generable r GDefault r => Generable (Either l r) _gdesc (Either l r) where
  mkGenerable = Right $ mkGenerable @r @GDefault

instance
  ( Generable l GDefault l
  , Generable r GDefault r
  ) =>
  Generable (l /\ r) _gdesc (l /\ r) where
  mkGenerable = mkGenerable @l @GDefault /\ mkGenerable @r @GDefault

newtype Int'Default0 = Int'Default0 Int

derive instance Newtype Int'Default0 _

instance Generable Int'Default0 _gdesc Int'Default0 where
  mkGenerable = Int'Default0 0

newtype Int'Default1 = Int'Default1 Int

derive instance Newtype Int'Default1 _

instance Generable Int'Default1 _gdesc Int'Default1 where
  mkGenerable = Int'Default1 1

instance
  ( Row'Mker Rec''GDefault (Record row) Identity
  ) =>
  Generable (Record row) GDefault (Record row) where
  mkGenerable = unwrap $ row'mker @Rec''GDefault @(Record row) @Identity

foreign import data Rec''GDefault :: Type

instance
  ( Generable focus GDefault focus
  ) =>
  Row'Mk Rec''GDefault focus Identity where
  row'mk _ = Identity (mkGenerable @focus @GDefault)

instance
  ( Row'Mker Rec''GEffDefault (Record row) Effect
  ) =>
  Generable (Record row) GEffDefault (Effect (Record row)) where
  mkGenerable = row'mker @Rec''GEffDefault @(Record row) @Effect

foreign import data Rec''GEffDefault :: Type

instance
  ( Generable focus GEffDefault (Effect focus)
  ) =>
  Row'Mk Rec''GEffDefault focus Effect where
  row'mk _ = mkGenerable @focus @GEffDefault

g
  :: forall @tag v
   . Generable tag GDefault v
  => v
g = mkGenerable @tag @GDefault

g'
  :: forall @tag @gdesc v
   . Generable tag gdesc v
  => v
g' = mkGenerable @tag @gdesc

g1
  :: forall @tag @t1 v. Generable tag (G1 t1) v => v
g1 = mkGenerable @tag @(G1 t1)

g2
  :: forall @tag @t1 @t2 v
   . Generable tag (G2 t1 t2) v
  => v
g2 = mkGenerable @tag @(G2 t1 t2)

---------------------------------------------------------------------
