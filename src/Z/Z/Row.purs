module Z.Z.Row
  ( RowSummonMap
  , RowSummonMk
  , RowSummonPam
  , class Row'Map
  , class Row'Maper
  , class Row'Maper'rows
  , class Row2'Mk
  , class Row2'Mker
  , class Row2'Mker'rows
  , class RowSummon
  , class RowSummoner
  , class RowSummonerDef
  , class RowSummonerMaps
  , class RowSummonerMapsRows
  , class RowSummonerPams
  , class RowSummonerPamsRows
  , class RowSummonerRows
  , row'map
  , row'maper
  , row'maper'rows
  , row2'mk
  , row2'mker
  , row2'mker'rows
  , rowSummon
  , rowSummoner
  , rowSummonerRows
  ) where

import Prelude

import Data.List (List(..))
import Data.Newtype (class Newtype, wrap)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.Tuple.Nested (type (/\), (/\))
import Data.Variant (Variant)
import Foreign.Object (Object)
import Prim.Row (class Cons, class Lacks, class Union)
import Prim.RowList as RL
import Record as Rec
import Type.Proxy (Proxy(..))
import Unsafe.Coerce (unsafeCoerce)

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

class Row2'Mk tag tOut m tIn | tag tOut -> tIn m where
  row2'mk :: String -> tIn -> m tOut

class Row2'Mker tag tOut m tIn | tag tOut -> tIn m where
  row2'mker :: tIn -> m tOut

class
  Row2'Mker'rows tag rowListOut rowOut m rowListIn rowIn
  | tag rowListOut -> rowOut m rowListIn rowIn where
  row2'mker'rows :: Record rowIn -> m (Record rowOut)

instance Monad m => Row2'Mker'rows tag RL.Nil () m RL.Nil () where
  row2'mker'rows _ = pure {}

instance
  ( IsSymbol key
  , Row2'Mk tag focusOut m focusIn
  , Lacks key rowOutTail
  , Cons key focusOut rowOutTail rowOut
  , Cons key focusIn rowInTail rowIn
  , Row2'Mker'rows tag rowListOutTail rowOutTail m rowListInTail rowInTail
  , Monad m
  ) =>
  Row2'Mker'rows tag
    (RL.Cons key focusOut rowListOutTail)
    rowOut
    m
    (RL.Cons key focusIn rowListInTail)
    rowIn where
  row2'mker'rows recIn = do
    rest <- row2'mker'rows @tag @rowListOutTail (unsafeCoerce recIn)
    currEl <- row2'mk @tag @focusOut @m (reflectSymbol $ Proxy @key)
      (Rec.get (Proxy @key) recIn)
    pure (Rec.insert (Proxy @key) currEl rest)

instance
  ( RL.RowToList rowOut rowListOut
  , RL.RowToList rowIn rowListIn
  , Row2'Mker'rows tag rowListOut rowOut m rowListIn rowIn
  ) =>
  Row2'Mker tag (Record rowOut) m (Record rowIn) where
  row2'mker recIn = row2'mker'rows @tag @rowListOut recIn

------------------------------------------------------------------

class Row'Map tag tIn m tOut | tag tIn -> tOut m where
  row'map :: String -> tIn -> m tOut

class Row'Maper tag tIn m tOut | tag tIn -> tOut m where
  row'maper :: tIn -> m tOut

class
  Row'Maper'rows tag rowListIn rowIn m rowListOut rowOut
  | tag rowListIn -> rowIn m rowListOut rowOut where
  row'maper'rows :: Record rowIn -> m (Record rowOut)

instance Monad m => Row'Maper'rows tag RL.Nil () m RL.Nil () where
  row'maper'rows _ = pure {}

instance
  ( IsSymbol key
  , Row'Map tag focusIn m focusOut
  , Lacks key rowOutTail
  , Cons key focusOut rowOutTail rowOut
  , Cons key focusIn rowInTail rowIn
  , Row'Maper'rows tag rowListInTail rowInTail m rowListOutTail rowOutTail
  , Monad m
  ) =>
  Row'Maper'rows tag
    (RL.Cons key focusIn rowListInTail)
    rowIn
    m
    (RL.Cons key focusOut rowListOutTail)
    rowOut where
  row'maper'rows recIn = do
    rest <- row'maper'rows @tag @rowListInTail (unsafeCoerce recIn)
    currEl <- row'map @tag @focusIn @m (reflectSymbol $ Proxy @key)
      (Rec.get (Proxy @key) recIn)
    pure (Rec.insert (Proxy @key) currEl rest)

instance
  ( RL.RowToList rowOut rowListOut
  , RL.RowToList rowIn rowListIn
  , Row'Maper'rows tag rowListIn rowIn m rowListOut rowOut
  ) =>
  Row'Maper tag (Record rowIn) m (Record rowOut) where
  row'maper recIn = row'maper'rows @tag @rowListIn recIn