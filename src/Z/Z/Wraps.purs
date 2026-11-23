module Z.Z.Wraps
  ( class Unwraps
  , class Wraps
  , unwrapRest
  , unwrap_
  , wrap_
  , wrapped
  ) where

import Prelude

import Data.Tuple (Tuple(..))
import Z.Z.Defaultable (class Generable, GDefault, g)

class Wraps o i | o -> i where
  unwrap_ :: o -> i

class Wraps o i <= Unwraps o rest i | o -> rest i where
  wrapped :: i -> rest -> o
  unwrapRest :: o -> rest

wrap_
  :: forall @o rest i
   . Generable rest GDefault rest
  => Unwraps o rest i
  => i
  -> o
wrap_ i = wrapped @o i $ g @rest

instance Wraps (Tuple l r) l where
  unwrap_ (Tuple l _) = l

instance Unwraps (Tuple l r) r l where
  wrapped l r = (Tuple l r)
  unwrapRest (Tuple _ r) = r