module Z.Z.PartialRow
  ( PCons
  , PNil
  , PRow
  , PartialRow
  , class PConsSym
  , class PRowToRow
  , class PUnionRows
  , class PUnionRowsRL
  , class PUnionTo
  ) where

import Prelude

import Data.Symbol (class IsSymbol)
import Prim.RowList as RL
import Type.Equality (class TypeEquals)
import Z.Z.Core (class ConsSymbol)

foreign import data PartialRow :: Type
foreign import data PRow :: Row Type -> PartialRow
foreign import data PNil :: PartialRow
foreign import data PCons :: forall k. Symbol -> Type -> k -> PartialRow

class PRowToRow prow row | prow -> row

instance PRowToRow PNil ()
instance PRowToRow (PRow row) row
instance
  ( PRowToRow prowTail rowTail
  , ConsSymbol p v rowTail row
  ) =>
  PRowToRow (PCons p v prowTail) row

class PUnionTo pInit pFull pAdded | pInit pFull -> pAdded

instance pUnionToConsEq ::
  PUnionTo pInit pInit PNil
else instance pUnionToPConsRest ::
  PUnionTo pInit pFullTail pAddedTail =>
  PUnionTo pInit (PCons p v pFullTail) (PCons p v pAddedTail)

class IsSymbol p <= PConsSym p v x' x | p x -> v x'

instance pc3 :: ConsSymbol p v x' x => PConsSym p v (PRow x') (PRow x)
instance pc1 :: (IsSymbol p) => PConsSym p v x' (PCons p v x')
else instance pc2 ::
  PConsSym p v x'' x' =>
  PConsSym p v (PCons p' v' x'') (PCons p' v' x')

class PUnionRowsRL xRL pIn pOut | xRL pIn -> pOut

instance PUnionRowsRL RL.Nil pIn pIn

instance
  PUnionRowsRL xRLTail pIn pOutTail =>
  PUnionRowsRL (RL.Cons p v xRLTail) pIn (PCons p v pOutTail)

class PUnionRows x pIn pOut | x pIn -> pOut

instance
  ( RL.RowToList x xRL
  , PUnionRowsRL xRL pIn pOut
  ) =>
  PUnionRows x pIn pOut
