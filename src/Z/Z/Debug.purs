module Z.Z.Debug
  ( traceMJsStr
  , module Debug
  ) where

import Prelude

import Debug
  ( class DebugWarning
  , debugger
  , spy
  , spyWith
  , trace
  , traceM
  , traceTime
  ) as Debug

traceMJsStr :: forall m a. Monad m => a -> m Unit
traceMJsStr a = Debug.traceM $ js_stringifyAny a

foreign import js_stringifyAny :: forall a. a -> String