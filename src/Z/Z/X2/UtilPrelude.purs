module Z.Z.X2.UtilPrelude (module M) where

import Prelude

import Data.Either (Either(..)) as M
import Data.Functor.Variant (class Contractable, contract) as M
import Data.Identity (Identity(..)) as M
import Data.Maybe (Maybe(..)) as M
import Data.Newtype (class Newtype, unwrap, wrap) as M
import Data.Symbol (class IsSymbol, reflectSymbol, reifySymbol) as M
import Data.Tuple (Tuple(..), curry, fst, snd, swap, uncurry) as M
import Data.Tuple.Nested
  ( type (/\)
  , T10
  , T11
  , T2
  , T3
  , T4
  , T5
  , T6
  , T7
  , T8
  , T9
  , Tuple1
  , Tuple10
  , Tuple2
  , Tuple3
  , Tuple4
  , Tuple5
  , Tuple6
  , Tuple7
  , Tuple8
  , Tuple9
  , curry1
  , curry10
  , curry2
  , curry3
  , curry4
  , curry5
  , curry6
  , curry7
  , curry8
  , curry9
  , get1
  , get10
  , get2
  , get3
  , get4
  , get5
  , get6
  , get7
  , get8
  , get9
  , over1
  , over10
  , over2
  , over3
  , over4
  , over5
  , over6
  , over7
  , over8
  , over9
  , tuple1
  , tuple10
  , tuple2
  , tuple3
  , tuple4
  , tuple5
  , tuple6
  , tuple7
  , tuple8
  , tuple9
  , uncurry1
  , uncurry10
  , uncurry2
  , uncurry3
  , uncurry4
  , uncurry5
  , uncurry6
  , uncurry7
  , uncurry8
  , uncurry9
  , (/\)
  ) as M
import Effect (Effect) as M
import Effect.Exception (throw) as M
import Effect.Unsafe (unsafePerformEffect) as M
import Parsing (Parser) as M
import Prelude
  ( class Applicative
  , class Apply
  , class Bind
  , class BooleanAlgebra
  , class Bounded
  , class Category
  , class CommutativeRing
  , class Discard
  , class DivisionRing
  , class Eq
  , class EuclideanRing
  , class Field
  , class Functor
  , class HeytingAlgebra
  , class Monad
  , class Monoid
  , class Ord
  , class Ring
  , class Semigroup
  , class Semigroupoid
  , class Semiring
  , class Show
  , type (~>)
  , Ordering(..)
  , Unit
  , Void
  , absurd
  , add
  , ap
  , append
  , apply
  , between
  , bind
  , bottom
  , clamp
  , compare
  , comparing
  , compose
  , conj
  , const
  , degree
  , discard
  , disj
  , div
  , eq
  , flap
  , flip
  , gcd
  , identity
  , ifM
  , join
  , lcm
  , liftA1
  , liftM1
  , map
  , max
  , mempty
  , min
  , mod
  , mul
  , negate
  , not
  , notEq
  , one
  , otherwise
  , pure
  , recip
  , show
  , sub
  , top
  , unit
  , unless
  , unlessM
  , void
  , when
  , whenM
  , zero
  , (#)
  , ($)
  , ($>)
  , (&&)
  , (*)
  , (*>)
  , (+)
  , (-)
  , (/)
  , (/=)
  , (<)
  , (<#>)
  , (<$)
  , (<$>)
  , (<*)
  , (<*>)
  , (<<<)
  , (<=)
  , (<=<)
  , (<>)
  , (<@>)
  , (=<<)
  , (==)
  , (>)
  , (>=)
  , (>=>)
  , (>>=)
  , (>>>)
  , (||)
  ) as M
import Prim.Row
  ( class Cons
  , class Lacks
  , class Nub
  , class Union
  , Cons
  , Lacks
  , Nub
  , Union
  ) as M
import Type.Equality (class TypeEquals) as M
import Type.Proxy (Proxy(..)) as M
import Z.Z.Barlow (class ConstructBarlow'Get') as M
import Z.Z.Core
  ( class ConsSymbol
  , class Resulting
  , type ($)
  , type ($->)
  , type (:&->)
  , JsError
  , ParseError
  , T'apply
  , T'const
  , T'id
  , T2'0
  , T2'1
  , eOr'_
  , invert
  , may'_
  , rec'get
  , resultVal
  , runParser
  , unsafeRunEffM
  ) as M
import Z.Z.Define.Default (class Def'Default, defDefault) as M
import Z.Z.Define.Instance
  ( class Def'Method
  , class Def'Property
  , class Def'RWMethod
  , class Def'RWProperty
  , class InstFn
  , DefL'Method
  , DefM'AddAt
  , DefM'ClearAt
  , DefM'ConsAt
  , DefM'Delete
  , DefM'EntriesAt
  , DefM'HeadEntriesAt
  , DefM'HeadKeysAt
  , DefM'HeadSizeAt
  , DefM'Insert
  , DefM'Lookup
  , DefM'PushAt
  , DefM'SizeAt
  , instFn
  , instRWCallImpl
  , instRWGetImpl
  ) as M
import Z.Z.Id (IdentP'Hole, _0) as M
import Z.Z.It (class Iterable, forM_, reduceM) as M
import Z.Z.Promise (EffPromise) as M
import Z.Z.Row
  ( class RowHandler
  , class RowMRecordMap
  , class RowMRecordMapTo
  , rowRec
  ) as M
import Z.Z.Run2
  ( class RunRt
  , Ctx'Except
  , Run'
  , RunA
  , RunFn
  , RunRowMw
  , RunS
  , ctxE'mapAt
  , ctxE'runAt
  , ctxExc'throw
  , ctxR'askAt
  , ctxR'askAtB
  , ctxR'runAt
  , ctxR'runMerged
  ) as M
import Z.Z.ThenableR2
  ( Tag'Sync
  , async'fromEff
  , async'fromEffPromise
  , thenableR'fromSync
  ) as M
import Z.Z.Variant (class IsVariant, var'inj) as M
import Z.Z.Wraps
  ( class Unwraps
  , class Wraps
  , unwrap_
  , wrap_
  , wrapped
  ) as M
