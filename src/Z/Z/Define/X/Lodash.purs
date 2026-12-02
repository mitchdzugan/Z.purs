module Z.Z.Define.X.Lodash
  ( x_Alter
  , x_Cons
  , x_ConsAt
  , x_Eval
  , x_Eval_
  , x_Exec
  , x_Exec_
  , x_Freeze
  , x_Insert
  , x_Lookup
  , x_Modify
  , x_Run
  , x_Run_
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

x_Eval :: forall @v p psym. T'use'_'AsSym p (T'xEval (->) psym v)
x_Eval = xEval @p @v

x_Eval_ :: forall @v p psym. T'use'_'AsSym p (T'xEval T'useDefault psym v)
x_Eval_ = xEval_ @p

x_Exec :: forall @v p. T'use'_'AsSym p (T'xExec (->) v)
x_Exec = xExec @p @v

x_Exec_ :: forall @v p. T'use'_'AsSym p (T'xExec T'useDefault v)
x_Exec_ = xExec_ @p

x_Run :: forall @v p psym. T'use'_'AsSym p (T'xRun (->) psym v)
x_Run = xRun @p @v

x_Run_ :: forall @v p psym. T'use'_'AsSym p (T'xRun T'useDefault psym v)
x_Run_ = xRun_ @p

x_Alter :: forall p. T'use'_'AsSym p T'xAlter
x_Alter = xAlter @p

x_ConsAt :: forall p. T'use'_'AsSym p T'xConsAt
x_ConsAt = xConsAt @p

x_Cons :: forall p. T'use'_'AsSym p T'xCons
x_Cons = xCons @p

x_Freeze :: forall @v p. T'use'_'AsSym p (T'xFreeze v)
x_Freeze = xFreeze @p @v

x_Insert :: forall p. T'use'_'AsSym p T'xInsert
x_Insert = xInsert @p

x_Lookup :: forall p. T'use'_'AsSym p T'xLookup
x_Lookup = xLookup @p

x_Modify :: forall p. T'use'_'AsSym p T'xModify
x_Modify = xModify @p