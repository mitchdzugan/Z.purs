module Z.Z.Row
  ( RowSummonMap
  , RowSummonMk
  , RowSummonPam
  , class IsRecord
  , class RowSummon
  , class RowSummoner
  , class RowSummonerDef
  , class RowSummonerMaps
  , class RowSummonerMapsRows
  , class RowSummonerPams
  , class RowSummonerPamsRows
  , class RowSummonerRows
  , fromRecord
  , rowSummon
  , rowSummoner
  , rowSummonerRows
  , toRecord
  ) where

import Prelude

import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Symbol (class IsSymbol)
import Prim.Row (class Cons, class Lacks)
import Prim.RowList as RL
import Record as Rec
import Type.Proxy (Proxy(..))
import Z.Z.It (Iterator, it'empty, it'preface)

------------------------------------------------------------------

class IsRecord t v | t -> v where
  toRecord :: t -> Record v
  fromRecord :: Record v -> t

instance IsRecord (Record v) v where
  toRecord = identity
  fromRecord = identity
else instance (Newtype t (Record v)) => IsRecord t v where
  toRecord = unwrap
  fromRecord = wrap

------------------------------------------------------------------------------

class RowSummon :: forall k1 k2. k1 -> k2 -> Type -> (k2 -> Type) -> Constraint
class RowSummon tag to param m | tag to -> param m where
  rowSummon :: param -> m to

class RowSummonerRows
  :: forall k1 k2 k3 k4 k5
   . k1
  -> k2
  -> k3
  -> k4
  -> k5
  -> Row Type
  -> Type
  -> (Type -> Type)
  -> Constraint
class
  RowSummonerRows tag pRowList vRowList pFullRow pRow vRow param m
  | tag pRowList vRowList pFullRow -> pRow vRow param m where
  rowSummonerRows :: param -> m (Record vRow)

instance
  ( Monad m
  ) =>
  RowSummonerRows tag RL.Nil RL.Nil pFullRow () () param m where
  rowSummonerRows _ = pure {}

instance
  ( Monad m
  , IsSymbol key
  , Cons key pFocus pRowTail pRow
  , Cons key vFocus vRowTail vRow
  , Lacks key vRowTail
  , RowSummon (tag key pFocus pFullRow) vFocus param m
  , RowSummonerRows tag
      pRowListTail
      vRowListTail
      pFullRow
      pRowTail
      vRowTail
      param
      m
  ) =>
  RowSummonerRows tag
    (RL.Cons key pFocus pRowListTail)
    (RL.Cons key vFocus vRowListTail)
    pFullRow
    pRow
    vRow
    param
    m where
  rowSummonerRows param = do
    rest <- rowSummonerRows @tag @pRowListTail @vRowListTail @pFullRow param
    currEl <- rowSummon @(tag key pFocus pFullRow) @vFocus param
    pure (Rec.insert (Proxy @key) currEl rest)

class RowSummoner
  :: forall k1 k2. k1 -> k2 -> Type -> (k2 -> Type) -> Constraint
class RowSummoner tag to param m | tag -> to param m where
  rowSummoner :: param -> m to

class RowSummonerDef
  :: forall k1 k2 k3 k4 k5 k6 k7 k8
   . k1
  -> k2
  -> k3
  -> k4
  -> k5
  -> k6
  -> k7
  -> k8
  -> Constraint
class
  RowSummonerDef rsDef tag to param m pRrowList vRrowList pRow
  | rsDef -> tag to param m pRrowList vRrowList pRow

-----------------------------------

foreign import data RowSummonMap
  :: forall k1 k2. k1 -> k2 -> Type

class RowSummonerMapsRows
  :: forall k1 k2 k3 k4 k5 k6. k1 -> k2 -> k3 -> k4 -> k5 -> k6 -> Constraint
class
  RowSummonerMapsRows tag pFullRow pRowList vRowList pRow vRow
  | tag pFullRow pRowList -> vRowList pRow vRow

instance RowSummonerMapsRows tag pFullRow RL.Nil RL.Nil () ()

instance
  ( RowSummonerMapsRows tag pFullRow pRowListTail vRowListTail pRowTail vRowTail
  , RowSummon (tag key pFocus pFullRow) vFocus param m
  ) =>
  RowSummonerMapsRows tag
    pFullRow
    (RL.Cons key pFocus pRowListTail)
    (RL.Cons key vFocus vRowListTail)
    pRow
    vRow

class RowSummonerMaps :: forall k1 k2 k3 k4. k1 -> k2 -> k3 -> k4 -> Constraint
class RowSummonerMaps tag pRow vRow vRrowList | tag pRow -> vRow vRrowList

instance
  ( RL.RowToList pRow pRrowList
  , RowSummonerMapsRows tag pRow pRrowList vRrowList pRow vRow
  ) =>
  RowSummonerMaps tag pRow vRow vRrowList

instance
  ( Monad m
  , RL.RowToList pRow pRrowList
  , RowSummonerMaps tag pRow vRow vRrowList
  , RowSummonerRows tag pRrowList vRrowList pRow pRow vRow (Record pRow) m
  ) =>
  RowSummonerDef (RowSummonMap pRow tag)
    tag
    (Record vRow)
    (Record pRow)
    m
    pRrowList
    vRrowList
    pRow

-----------------------------------

foreign import data RowSummonPam
  :: forall k1 k2. k1 -> k2 -> Type

class RowSummonerPamsRows
  :: forall k1 k2 k3 k4 k5. k1 -> k2 -> k3 -> k4 -> k5 -> Constraint
class
  RowSummonerPamsRows tag vRowList pRowList vRow pRow
  | tag vRowList -> pRowList vRow pRow

instance RowSummonerPamsRows tag RL.Nil RL.Nil () ()

instance
  ( RowSummonerPamsRows tag vRowListTail pRowListTail vRowTail pRowTail
  , IsSymbol key
  , Cons key vFocus vRowTail vRow
  , Cons key pFocus pRowTail pRow
  , RowSummon (tag key vFocus vRow) vFocus { | pRow } m
  ) =>
  RowSummonerPamsRows tag
    (RL.Cons key vFocus vRowListTail)
    (RL.Cons key pFocus pRowListTail)
    vRow
    pRow

class RowSummonerPams :: forall k1 k2 k3 k4. k1 -> k2 -> k3 -> k4 -> Constraint
class RowSummonerPams tag vRow pRow pRrowList | tag vRow -> pRow pRrowList

instance
  ( RL.RowToList vRow vRrowList
  , RowSummonerPamsRows tag vRrowList pRrowList vRow pRow
  ) =>
  RowSummonerPams tag vRow pRow pRrowList

instance
  ( Monad m
  , RL.RowToList vRow vRrowList
  , RowSummonerPams tag vRow pRow pRrowList
  , RowSummonerRows tag vRrowList vRrowList vRow vRow vRow (Record pRow) m
  ) =>
  RowSummonerDef (RowSummonPam vRow tag)
    tag
    (Record vRow)
    (Record pRow)
    m
    vRrowList
    vRrowList
    vRow

-----------------------------------

foreign import data RowSummonMk
  :: forall k1 k2. k1 -> k2 -> Type

instance
  ( Monad m
  , RL.RowToList pRow pRrowList
  , RL.RowToList vRow vRrowList
  , RowSummonerRows tag pRrowList vRrowList pRow pRow vRow param m
  ) =>
  RowSummonerDef (RowSummonMk pRow tag)
    tag
    (Record vRow)
    param
    m
    pRrowList
    vRrowList
    pRow

-----------------------------------

instance
  ( Monad m
  , RowSummonerDef rsDef tag { | vRow } param m pRrowList vRrowList pRow
  , RowSummonerRows tag pRrowList vRrowList pRow pRow vRow param m
  ) =>
  RowSummoner rsDef { | vRow } param m where
  rowSummoner = rowSummonerRows @tag @pRrowList @vRrowList @pRow

------------------------------------------------------------------

------------------------------------------------------------------------------

class RowSummonerIt
  :: forall k1 k2 k3 k4 k5
   . k1
  -> k2
  -> k3
  -> k4
  -> k5
  -> Type
  -> (k5 -> Type)
  -> Constraint
class
  RowSummonerIt tag pRowList pFullRow pRow v param m
  | tag pRowList pFullRow -> pRow v param m where
  rowSummonerIt :: param -> Iterator (m v)

instance
  ( Monad m
  ) =>
  RowSummonerIt tag RL.Nil pFullRow () v param m where
  rowSummonerIt _ = it'empty

instance
  ( Monad m
  , IsSymbol key
  , Cons key pFocus pRowTail pRow
  , Lacks key pRowTail
  , RowSummon (tag key pFocus pFullRow) v param m
  , RowSummonerIt tag
      pRowListTail
      pFullRow
      pRowTail
      v
      param
      m
  ) =>
  RowSummonerIt tag
    (RL.Cons key pFocus pRowListTail)
    pFullRow
    pRow
    v
    param
    m where
  rowSummonerIt param =
    it'preface (rowSummon @(tag key pFocus pFullRow) @v param) $
      rowSummonerIt @tag @pRowListTail @pFullRow param
