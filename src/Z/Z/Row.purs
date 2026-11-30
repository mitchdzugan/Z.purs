module Z.Z.Row
  ( RecordPartial
  , RowInjM2
  , RowKVM
  , RowMatchFn
  , RowOn
  , class RowFirst
  , class RowGenericM
  , class RowHandler
  , class RowItM2RowRes'Rows
  , class RowItMRowRes
  , class RowItMRowRes'Rows
  , class RowItRowParam
  , class RowItRowParam'Rows
  , class RowMRecordMap
  , class RowMRecordMapTo
  , class RowMRecordMk
  , class RowMRecordMk_
  , class RowOnImpl
  , class RowSummonerIt
  , handleRow
  , rowFirst
  , rowOn
  , rowRec
  , rowSummonerIt
  ) where

import Prelude

import Control.Monad.Rec.Class (class MonadRec)
import Data.Identity (Identity(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Variant (class VariantMatchCases, Variant, inj, match)
import Effect (Effect)
import Prim.Row (class Cons, class Union)
import Prim.RowList as RL
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)
import Z.Z.Core (JsAny, jsAny, unsafeRunEffM)
import Z.Z.It (Iterator, forM_, it'empty, it'preface, it'process_)

------------------------------------------------------------------------------

class RowHandler :: forall k1. k1 -> Type -> Type -> Constraint
class RowHandler tag param res | tag -> param res where
  handleRow :: param -> res

------------------------------------------------------------------------------

foreign import data RowMatchFn
  :: forall k1. k1 -> Symbol -> Type -> Row Type -> Type

instance
  ( RowHandler (tag p pv pRow) pv res
  , IsSymbol p
  ) =>
  RowHandler (RowMatchFn tag p pv pRow) Unit (Identity (pv -> res)) where
  handleRow _ = Identity (handleRow @(tag p pv pRow))

------------------------------------------------------------------------------

foreign import data RowKVM
  :: forall k1. k1 -> Symbol -> Type -> Row Type -> Type

instance
  ( RowHandler (tag p pv pRow) param (m res)
  , IsSymbol p
  , Monad m
  ) =>
  RowHandler (RowKVM tag p pv pRow) param (m (String /\ JsAny)) where
  handleRow param = flip map (handleRow @(tag p pv pRow) param)
    \v -> reflectSymbol (Proxy @p) /\ jsAny v

------------------------------------------------------------------------------

foreign import data RowInjM2
  :: forall k1. Row Type -> k1 -> Symbol -> Type -> Row Type -> Type

instance
  ( RowHandler (tag p pv pRow) param (m1 (m2 res))
  , IsSymbol p
  , Cons p res resFull' resFull
  , Monad m1
  , Monad m2
  ) =>
  RowHandler (RowInjM2 resFull tag p pv pRow)
    param
    (m1 (m2 (Variant resFull))) where
  handleRow param = map (map (inj (Proxy @p))) $
    handleRow @(tag p pv pRow) param

------------------------------------------------------------------------------

class RowSummonerIt
  :: forall k1 k2 k3 k4
   . k1
  -> k2
  -> k3
  -> k4
  -> Type
  -> Type
  -> Constraint
class
  RowSummonerIt tag pRowList pFullRow pRow param res
  | tag pRowList pFullRow -> pRow param res where
  rowSummonerIt :: param -> Iterator res

instance
  RowSummonerIt tag RL.Nil pFullRow () param res where
  rowSummonerIt _ = it'empty

instance
  ( IsSymbol key
  , Cons key pFocus pRowTail pRow
  , RowHandler (tag key pFocus pFullRow) param res
  , RowSummonerIt tag
      pRowListTail
      pFullRow
      pRowTail
      param
      res
  ) =>
  RowSummonerIt tag
    (RL.Cons key pFocus pRowListTail)
    pFullRow
    pRow
    param
    res where
  rowSummonerIt param =
    it'preface (handleRow @(tag key pFocus pFullRow) param) $
      rowSummonerIt @tag @pRowListTail @pFullRow param

-------------------------------------------------

class RowItRowParam'Rows
  :: forall k1 k2 k3 k4 k5 k6. k1 -> k2 -> k3 -> k4 -> k5 -> k6 -> Constraint
class
  RowItRowParam'Rows tag pFullRow pRowList rowWrap paramRow paramRowList
  | tag pFullRow pRowList -> rowWrap paramRow paramRowList

instance RowItRowParam'Rows tag pFullRow RL.Nil rowWrap () RL.Nil
instance
  ( RowHandler (tag key pFocus pFullRow) (rowWrap paramRow) res
  , IsSymbol key
  , Cons key paramFocus paramRowTail paramRow
  , RowItRowParam'Rows tag pFullRow pRowListTail rowWrap paramRowTail
      paramRowListTail
  ) =>
  RowItRowParam'Rows tag
    pFullRow
    (RL.Cons key pFocus pRowListTail)
    rowWrap
    paramRow
    (RL.Cons key paramFocus paramRowListTail)

class RowItRowParam
  :: forall k1 k2 k3 k4 k5
   . k1
  -> Row k2
  -> RL.RowList k2
  -> k3
  -> k4
  -> k5
  -> Constraint
class
  ( RL.RowToList pRow pRowList
  , RowItRowParam'Rows tag pRow pRowList rowWrap paramRow paramRowList
  ) <=
  RowItRowParam tag pRow pRowList rowWrap paramRow paramRowList
  | tag pRow -> pRowList paramRow paramRowList

instance
  ( RL.RowToList pRow pRowList
  , RowItRowParam'Rows tag pRow pRowList rowWrap paramRow paramRowList
  ) =>
  RowItRowParam tag pRow pRowList rowWrap paramRow paramRowList

-------------------------------------------------

class RowItMRowRes'Rows
  :: forall k1 k2 k3 k4 k5. k1 -> k2 -> k3 -> k4 -> k5 -> Constraint
class
  RowItMRowRes'Rows tag pFullRow pRowList resRow resRowList
  | tag pFullRow pRowList -> resRow resRowList

instance RowItMRowRes'Rows tag pFullRow RL.Nil () RL.Nil
instance
  ( RowHandler (tag key pFocus pFullRow) param (m resFocus)
  , IsSymbol key
  , Cons key resFocus resRowTail resRow
  , RowItMRowRes'Rows tag pFullRow pRowListTail resRowTail resRowListTail
  ) =>
  RowItMRowRes'Rows tag
    pFullRow
    (RL.Cons key pFocus pRowListTail)
    resRow
    (RL.Cons key resFocus resRowListTail)

class RowItMRowRes
  :: forall k1 k2 k3 k4. k1 -> Row k2 -> RL.RowList k2 -> k3 -> k4 -> Constraint
class
  ( RL.RowToList pRow pRowList
  , RowItMRowRes'Rows tag pRow pRowList resRow resRowList
  ) <=
  RowItMRowRes tag pRow pRowList resRow resRowList
  | tag pRow -> pRowList resRow resRowList

instance
  ( RL.RowToList pRow pRowList
  , RowItMRowRes'Rows tag pRow pRowList resRow resRowList
  ) =>
  RowItMRowRes tag pRow pRowList resRow resRowList

-------------------------------------------------

class RowItM2RowRes'Rows
  :: forall k1 k2 k3 k4 k5. k1 -> k2 -> k3 -> k4 -> k5 -> Constraint
class
  RowItM2RowRes'Rows tag pFullRow pRowList resRow resRowList
  | tag pFullRow pRowList -> resRow resRowList

instance RowItM2RowRes'Rows tag pFullRow RL.Nil () RL.Nil
instance
  ( RowHandler (tag key pFocus pFullRow) param (m1 (m2 resFocus))
  , IsSymbol key
  , Cons key resFocus resRowTail resRow
  , RowItM2RowRes'Rows tag pFullRow pRowListTail resRowTail resRowListTail
  ) =>
  RowItM2RowRes'Rows tag
    pFullRow
    (RL.Cons key pFocus pRowListTail)
    resRow
    (RL.Cons key resFocus resRowListTail)

-------------------------------------------------

class RowFirst
  :: forall k1 k2. k1 -> k2 -> Type -> (Type -> Type) -> Row Type -> Constraint
class RowFirst tag pRow param m vRow | tag pRow -> param m vRow where
  rowFirst :: param -> m (Maybe (Variant vRow))

instance
  ( RowSummonerIt (RowInjM2 vRow tag) pRowList pRow pRow param
      (m (Maybe (Variant vRow)))
  , MonadRec m
  , RowItM2RowRes'Rows tag pRow pRowList vRow vRowList
  , RL.RowToList pRow pRowList
  ) =>
  RowFirst tag pRow param m vRow where
  rowFirst param = rowSummonerIt @(RowInjM2 vRow tag) @pRowList @pRow param #
    it'process_ (map Just) (pure Nothing)

-----------------------

class RowGenericM
  :: forall k1 k2 k3. k1 -> k2 -> k3 -> Type -> (Type -> Type) -> Constraint
class
  ( RowSummonerIt (RowKVM tag) pRowList pRow pRow param (m (String /\ JsAny))
  , MonadRec m
  ) <=
  RowGenericM tag pRow pRowList param m

instance
  ( RowSummonerIt (RowKVM tag) pRowList pRow pRow param (m (String /\ JsAny))
  , MonadRec m
  ) =>
  RowGenericM tag pRow pRowList param m

rowRec
  :: forall @tag @pRow pRowList param m vRow vRowList
   . RowItMRowRes tag pRow pRowList vRow vRowList
  => RowGenericM tag pRow pRowList param m
  => param
  -> m (Record vRow)
rowRec param = do
  partialRec <- unsafeRunEffM $ js_row_newPartialRec @vRow
  forM_ (rowSummonerIt @(RowKVM tag) @pRowList @pRow param) \m -> do
    k /\ v <- m
    unsafeRunEffM (js_row_partialRecInj k v partialRec)
  pure $ js_row_partialRecFreeze partialRec

-------------------------------------------------------

class RowMRecordMk
  :: forall k1 k2 k3
   . k1
  -> Row k2
  -> RL.RowList k2
  -> Type
  -> (Type -> Type)
  -> Row k3
  -> RL.RowList k3
  -> Constraint
class
  ( RowItMRowRes tag pRow pRowList vRow vRowList
  , RowGenericM tag pRow pRowList param m
  ) <=
  RowMRecordMk tag pRow pRowList param m vRow vRowList
  | tag pRow -> pRowList param m

instance
  ( RowItMRowRes tag pRow pRowList vRow vRowList
  , RowGenericM tag pRow pRowList param m
  ) =>
  RowMRecordMk tag pRow pRowList param m vRow vRowList

-------------------------------------------------------

class RowMRecordMk_
  :: forall k1 k2
   . k1
  -> Row k2
  -> RL.RowList k2
  -> Type
  -> (Type -> Type)
  -> Constraint
class
  ( RowMRecordMk tag pRow pRowList param m pRow pRowList
  ) <=
  RowMRecordMk_ tag pRow pRowList param m
  | tag pRow -> pRowList param m

instance
  ( RowMRecordMk tag pRow pRowList param m pRow pRowList
  ) =>
  RowMRecordMk_ tag pRow pRowList param m

-----------------------

class RowMRecordMap
  :: forall k1 k2 k3 k4
   . k1
  -> Row k2
  -> RL.RowList k2
  -> Type
  -> (Type -> Type)
  -> k3
  -> k4
  -> Constraint
class
  ( RowItMRowRes tag pRow pRowList vRow vRowList
  , RowGenericM tag pRow pRowList param m
  ) <=
  RowMRecordMap tag pRow pRowList param m vRow vRowList
  | tag pRow -> pRowList param m vRow vRowList

instance
  ( RowItMRowRes tag pRow pRowList vRow vRowList
  , RowGenericM tag pRow pRowList param m
  ) =>
  RowMRecordMap tag pRow pRowList param m vRow vRowList

-----------------------

class RowMRecordMapTo
  :: forall k1 k2 k3 k4
   . k1
  -> Row k2
  -> RL.RowList k2
  -> (k3 -> Type)
  -> k3
  -> k4
  -> (Type -> Type)
  -> Constraint
class
  ( RowItRowParam tag pRow pRowList rowWrap paramRow paramRowList
  , RowItMRowRes tag pRow pRowList pRow pRowList
  , RowGenericM tag pRow pRowList (rowWrap paramRow) m
  ) <=
  RowMRecordMapTo tag pRow pRowList rowWrap paramRow paramRowList m
  | tag pRow -> pRowList rowWrap paramRow paramRowList m

instance
  ( RowItRowParam tag pRow pRowList rowWrap paramRow paramRowList
  , RowItMRowRes tag pRow pRowList pRow pRowList
  , RowGenericM tag pRow pRowList (rowWrap paramRow) m
  ) =>
  RowMRecordMapTo tag pRow pRowList rowWrap paramRow paramRowList m

-----------------------

type RowOn :: forall k. k -> Row Type -> Type -> Type -> Type
type RowOn tag paramRow res tRest =
  forall cr pr' prl crl. RowOnImpl tag paramRow res cr pr' prl crl => tRest

class RowOnImpl
  :: forall k1
   . k1
  -> Row Type
  -> Type
  -> Row Type
  -> Row Type
  -> RL.RowList Type
  -> RL.RowList Type
  -> Constraint
class
  ( RL.RowToList casesRow casesRowList
  , VariantMatchCases casesRowList paramRow' res
  , Union paramRow' () paramRow
  , RowMRecordMk (RowMatchFn tag)
      paramRow
      paramRowList
      Unit
      Identity
      casesRow
      casesRowList
  ) <=
  RowOnImpl tag paramRow res casesRow paramRow' paramRowList casesRowList
  | tag paramRow res -> casesRow paramRow' paramRowList casesRowList where
  rowOn :: Variant paramRow -> res

instance
  ( RL.RowToList casesRow casesRowList
  , VariantMatchCases casesRowList paramRow' res
  , Union paramRow' () paramRow
  , RowMRecordMk (RowMatchFn tag)
      paramRow
      paramRowList
      Unit
      Identity
      casesRow
      casesRowList
  ) =>
  RowOnImpl tag paramRow res casesRow paramRow' paramRowList casesRowList where
  rowOn = match (unwrap $ rowRec @(RowMatchFn tag) @paramRow unit)

-----------------------

foreign import data RecordPartial :: Row Type -> Type

foreign import js_row_newPartialRec :: forall @row. Effect (RecordPartial row)
foreign import js_row_partialRecInj
  :: forall row
   . String
  -> JsAny
  -> RecordPartial row
  -> Effect Unit

js_row_partialRecFreeze :: forall row. RecordPartial row -> Record row
js_row_partialRecFreeze = unsafeCoerce