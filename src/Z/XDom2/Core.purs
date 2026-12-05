module Z.XDom2.Core where

import Z.XDom2.InternalPrelude

import Z.XDom2.Internal (ElProps, ReactEl)

type DomW' x = (domW :: XWriter (Array ReactEl) | x)
