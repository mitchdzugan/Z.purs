module Z.Z.Define.Monad
  ( (%-)
  , (%-/)
  , (%-\)
  , (%/)
  , (%\)
  , runnableEval
  , runnableEvalDefault
  , runnableExec
  , runnableExecDefault
  , runnableRunDefault
  ) where

import Prelude

import Data.Tuple (fst, snd)
import Data.Tuple.Nested (type (/\))
import Z.Z.Define.Default (class Def'Default, defDefault)

runnableEval
  :: forall arg m a res. Monad m => (arg -> m (a /\ res)) -> arg -> m a
runnableEval fm arg = fm arg <#> fst

runnableExec
  :: forall arg m res. Monad m => (arg -> m (Unit /\ res)) -> arg -> m res
runnableExec fm arg = fm arg <#> snd

runnableRunDefault
  :: forall arg1 arg2 m a
   . Monad m
  => Def'Default arg1
  => (arg1 -> arg2 -> m a)
  -> arg2
  -> m a
runnableRunDefault fm arg2 = fm defDefault arg2

runnableEvalDefault
  :: forall arg1 arg2 m a res
   . Monad m
  => Def'Default arg1
  => (arg1 -> arg2 -> m (a /\ res))
  -> arg2
  -> m a
runnableEvalDefault fm arg2 = runnableRunDefault fm arg2 <#> fst

runnableExecDefault
  :: forall arg1 arg2 m res
   . Monad m
  => Def'Default arg1
  => (arg1 -> arg2 -> m (Unit /\ res))
  -> arg2
  -> m res
runnableExecDefault fm arg2 = runnableRunDefault fm arg2 <#> snd

infixl 9 runnableEval as %/

infixl 9 runnableExec as %\

infixl 9 runnableRunDefault as %-
infixl 9 runnableEvalDefault as %-/
infixl 9 runnableExecDefault as %-\