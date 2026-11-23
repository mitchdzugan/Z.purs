module Z.Z.Row
  ( class Row'Map
  , class Row'Maper
  , class Row'Maper'rows
  , class Row'Mk
  , class Row'Mker
  , class Row'Mker'rows
  , class Row2'Mk
  , class Row2'Mker
  , class Row2'Mker'rows
  , row'map
  , row'maper
  , row'maper'rows
  , row'mk
  , row'mker
  , row'mker'rows
  , row2'mk
  , row2'mker
  , row2'mker'rows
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

class Row'Mk tag to m | tag to -> m where
  row'mk :: String -> m to

class Row'Mker tag to m | tag to -> m where
  row'mker :: m to

class Row'Mker'rows tag rowList row m | tag rowList -> row m where
  row'mker'rows :: Proxy rowList -> m (Record row)

instance Monad m => Row'Mker'rows tag RL.Nil () m where
  row'mker'rows _ = pure {}

instance
  ( IsSymbol key
  , Row'Mk tag focus m
  , Lacks key rowTail
  , Cons key focus rowTail row
  , Row'Mker'rows tag rowListTail rowTail m
  , Monad m
  ) =>
  Row'Mker'rows tag (RL.Cons key focus rowListTail) row m where
  row'mker'rows _ = do
    rest <- row'mker'rows @tag @rowListTail (Proxy @rowListTail)
    currEl <- row'mk @tag @focus @m (reflectSymbol $ Proxy @key)
    pure (Rec.insert (Proxy @key) currEl rest)

instance
  ( RL.RowToList row rowList
  , Row'Mker'rows tag rowList row m
  ) =>
  Row'Mker tag (Record row) m where
  row'mker = row'mker'rows @tag @rowList (Proxy @rowList)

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