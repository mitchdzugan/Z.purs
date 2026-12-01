module Z.Z.Define.X.Lodash
  ( _Alter
  , _Cons
  , _ConsAt
  , _Eval
  , _Eval_
  , _Exec
  , _Exec_
  , _Freeze
  , _Insert
  , _Lookup
  , _Modify
  , _Run
  , _Run_
  ) where

import Prelude

import Z.Z.Core (T'useAsSym)
import Z.Z.Define.X.Index
  ( T'useDefault
  , T'xAlter
  , T'xCons
  , T'xConsAt
  , T'xEval
  , T'xExec
  , T'xFreeze
  , T'xInsert
  , T'xLookup
  , T'xModify
  , T'xRun
  , xAlter
  , xCons
  , xConsAt
  , xEval
  , xEval_
  , xExec
  , xExec_
  , xFreeze
  , xInsert
  , xLookup
  , xModify
  , xRun
  , xRun_
  )

type T'use'_'AsSym p f = T'useAsSym "_" p f

_Eval :: forall @p @v. T'use'_'AsSym p (T'xEval (->) v)
_Eval = xEval @p @v

_Eval_ :: forall @p @v. T'use'_'AsSym p (T'xEval T'useDefault v)
_Eval_ = xEval_ @p

_Exec :: forall @p @v. T'use'_'AsSym p (T'xExec (->) v)
_Exec = xExec @p @v

_Exec_ :: forall @p @v. T'use'_'AsSym p (T'xExec T'useDefault v)
_Exec_ = xExec_ @p

_Run :: forall @p @v. T'use'_'AsSym p (T'xRun (->) v)
_Run = xRun @p @v

_Run_ :: forall @p @v. T'use'_'AsSym p (T'xRun T'useDefault v)
_Run_ = xRun_ @p

_Alter :: forall @p. T'use'_'AsSym p T'xAlter
_Alter = xAlter @p

_ConsAt :: forall @p. T'use'_'AsSym p T'xConsAt
_ConsAt = xConsAt @p

_Cons :: forall @p. T'use'_'AsSym p T'xCons
_Cons = xCons @p

_Freeze :: forall @p @v. T'use'_'AsSym p (T'xFreeze v)
_Freeze = xFreeze @p @v

_Insert :: forall @p. T'use'_'AsSym p T'xInsert
_Insert = xInsert @p

_Lookup :: forall @p. T'use'_'AsSym p T'xLookup
_Lookup = xLookup @p

_Modify :: forall @p. T'use'_'AsSym p T'xModify
_Modify = xModify @p