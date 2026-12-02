module Z.Z.Barlow
  ( class C'Barlow
  , class ConstructBarlow'ArrGet
  , class ConstructBarlow'ArrGet'
  , class ConstructBarlow'Get
  , class ConstructBarlow'Get'
  , class ConstructBarlow'MayGet
  , class ConstructBarlow'MayGet'
  , class ConstructBarlow'Set
  , class ConstructBarlow'Set'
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
import Data.List as List
import Data.Maybe.First (First) as MaybeFirst
import Data.Monoid.Endo as Endo
import Data.Profunctor.Strong (class Strong) as Strong
import Data.Symbol (class IsSymbol)
import Data.Symbol (class IsSymbol) as Symbol
import Type.Proxy (Proxy(..)) as Proxy
import Z.EXTERNAL.BARLOW.Barlow (class Barlow, barlow) as Barlow
import Z.EXTERNAL.BARLOW.Barlow.Construction (class ConstructBarlow) as BarlowCons
import Z.EXTERNAL.BARLOW.Barlow.Parser (class ParseSymbol)
import Z.EXTERNAL.BARLOW.Barlow.Parser (class ParseSymbol) as BarlowParse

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

--------------------

class
  C'Barlow p plns (Lens.Forget a) s t a b <=
  ConstructBarlow'Get p plns s t a b

instance
  C'Barlow p plns (Lens.Forget a) s t a b =>
  ConstructBarlow'Get p plns s t a b

class ConstructBarlow'Get p plns s s a a <= ConstructBarlow'Get' p plns s a

instance ConstructBarlow'Get p plns s s a a => ConstructBarlow'Get' p plns s a

--------------------

class
  C'Barlow p plns (Lens.Forget (MaybeFirst.First a)) s t a b <=
  ConstructBarlow'MayGet p plns s t a b

instance
  C'Barlow p plns (Lens.Forget (MaybeFirst.First a)) s t a b =>
  ConstructBarlow'MayGet p plns s t a b

class
  ConstructBarlow'MayGet p plns s s a a <=
  ConstructBarlow'MayGet' p plns s a

instance
  ConstructBarlow'MayGet p plns s s a a =>
  ConstructBarlow'MayGet' p plns s a

--------------------

class
  C'Barlow p plns (Lens.Forget (Endo.Endo Function (List.List a))) s t a b <=
  ConstructBarlow'ArrGet p plns s t a b

instance
  C'Barlow p plns (Lens.Forget (Endo.Endo Function (List.List a))) s t a b =>
  ConstructBarlow'ArrGet p plns s t a b

class
  ConstructBarlow'ArrGet p plns s s a a <=
  ConstructBarlow'ArrGet' p plns s a

instance
  ConstructBarlow'ArrGet p plns s s a a =>
  ConstructBarlow'ArrGet' p plns s a

--------------------

class C'Barlow p plns Function s t a b <= ConstructBarlow'Set p plns s t a b

instance C'Barlow p plns Function s t a b => ConstructBarlow'Set p plns s t a b

class ConstructBarlow'Set p plns s s a a <= ConstructBarlow'Set' p plns s a

instance ConstructBarlow'Set p plns s s a a => ConstructBarlow'Set' p plns s a
