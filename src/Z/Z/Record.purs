module Z.Z.Record
  ( class IsRecord
  , fromRecord
  , rec'complete
  , toRecord
  ) where

import Prelude

import Data.Newtype (class Newtype, unwrap, wrap)
import Prim.Row (class Nub, class Union)
import Record (disjointUnion)
import Z.Z.Define.Default (class Def'Default, defDefault)

class IsRecord t v | t -> v where
  toRecord :: t -> Record v
  fromRecord :: Record v -> t

instance IsRecord (Record v) v where
  toRecord = identity
  fromRecord = identity
else instance (Newtype t (Record v)) => IsRecord t v where
  toRecord = unwrap
  fromRecord = wrap

rec'complete
  :: forall t r1 r2 r3
   . IsRecord t r3
  => Union r1 r2 r3
  => Nub r3 r3
  => Def'Default (Record r2)
  => Record r1
  -> t
rec'complete r1 = fromRecord (disjointUnion r1 defDefault)