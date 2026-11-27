module Z.Z.Define.Default
  ( Bool'DefaultFalse(..)
  , Bool'DefaultTrue(..)
  , Int'Default0(..)
  , Int'Default1(..)
  , Rec''Default
  , class Def'Default
  , defDefault
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Identity (Identity(..))
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Data.Newtype (class Newtype, unwrap, wrap)
import Data.Tuple.Nested (type (/\), (/\))
import Type.Proxy (Proxy(..))
import Z.Z.Define.Core (class Define)
import Z.Z.It (Iterator, iter)
import Z.Z.Row
  ( class RowSummon
  , class RowSummoner
  , RowSummonMk
  , rowSummoner
  )

foreign import data DefL'Default :: Type -> Type

class Def'Default value where
  defDefault :: value

instance Def'Default value => Define (DefL'Default value) value where
  defAt = defDefault

instance Def'Default Unit where
  defDefault = unit

instance Def'Default Int where
  defDefault = 0

instance Def'Default Boolean where
  defDefault = false

instance Def'Default String where
  defDefault = ""

instance Def'Default (Maybe a) where
  defDefault = Nothing

instance Def'Default (Array a) where
  defDefault = []

instance Def'Default (Iterator a) where
  defDefault = iter []

instance Def'Default (List a) where
  defDefault = Nil

instance Def'Default (Proxy a) where
  defDefault = Proxy

instance Def'Default a => Def'Default (Identity a) where
  defDefault = Identity defDefault

instance Def'Default r => Def'Default (Either l r) where
  defDefault = Right defDefault

instance (Def'Default l, Def'Default r) => Def'Default (l /\ r) where
  defDefault = defDefault /\ defDefault

-----------

newtype Int'Default0 = Int'Default0 Int

derive instance Newtype Int'Default0 _

instance Def'Default Int'Default0 where
  defDefault = wrap 0

-----------

newtype Int'Default1 = Int'Default1 Int

derive instance Newtype Int'Default1 _

instance Def'Default Int'Default1 where
  defDefault = wrap 1

-----------

newtype Bool'DefaultTrue = Bool'DefaultTrue Boolean

derive instance Newtype Bool'DefaultTrue _

instance Def'Default Bool'DefaultTrue where
  defDefault = wrap true

-----------

newtype Bool'DefaultFalse = Bool'DefaultFalse Boolean

derive instance Newtype Bool'DefaultFalse _

instance Def'Default Bool'DefaultFalse where
  defDefault = wrap false

-----------

foreign import data Rec''Default :: Symbol -> Type -> Row Type -> Type

instance
  ( Def'Default focus
  ) =>
  RowSummon (Rec''Default p focus fullRow) focus Unit Identity where
  rowSummon _ = Identity (defDefault @focus)

instance
  ( RowSummoner (RowSummonMk row Rec''Default) (Record row) Unit Identity
  ) =>
  Def'Default (Record row) where
  defDefault = unwrap $ rowSummoner @(RowSummonMk row Rec''Default) unit

-----------
