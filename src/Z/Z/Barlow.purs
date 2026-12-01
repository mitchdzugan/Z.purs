module Z.Z.Barlow
  ( class C'Barlow
  , class ConstructBarlow'Get
  , class ConstructBarlow'Get'
  , module Barlow
  , module BarlowCons
  , module BarlowParse
  , module Lens
  , module MaybeFirst
  , module Proxy
  , module Strong
  , module Symbol
  ) where

import Data.Lens (Forget, Optic) as Lens
import Data.Maybe.First (First) as MaybeFirst
import Data.Profunctor.Strong (class Strong) as Strong
import Data.Symbol (class IsSymbol)
import Data.Symbol (class IsSymbol) as Symbol
import Type.Proxy (Proxy(..)) as Proxy
import Z.EXTERNAL.BARLOW.Barlow (class Barlow, barlow) as Barlow
import Z.EXTERNAL.BARLOW.Barlow.Construction (class ConstructBarlow) as BarlowCons
import Z.EXTERNAL.BARLOW.Barlow.Parser (class ParseSymbol)
import Z.EXTERNAL.BARLOW.Barlow.Parser (class ParseSymbol) as BarlowParse

class
  ( BarlowCons.ConstructBarlow plns (Lens.Forget a) s t a b
  , IsSymbol p
  , ParseSymbol p plns
  ) <=
  ConstructBarlow'Get p plns s t a b

instance
  ( BarlowCons.ConstructBarlow plns (Lens.Forget a) s t a b
  , IsSymbol p
  , ParseSymbol p plns
  ) =>
  ConstructBarlow'Get p plns s t a b

class ConstructBarlow'Get p plns s s a a <= ConstructBarlow'Get' p plns s a

instance (ConstructBarlow'Get p plns s s a a) => ConstructBarlow'Get' p plns s a

class
  ( BarlowParse.ParseSymbol sym lenses
  , Symbol.IsSymbol sym
  , BarlowCons.ConstructBarlow lenses p s t a b
  ) <=
  C'Barlow sym lenses p s t a b

instance
  ( BarlowParse.ParseSymbol sym lenses
  , Symbol.IsSymbol sym
  , BarlowCons.ConstructBarlow lenses p s t a b
  ) =>
  C'Barlow sym lenses p s t a b
