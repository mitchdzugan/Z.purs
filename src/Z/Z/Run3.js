import { IncrementalAdditions, IncrementalMap } from "@dz-ssbm/zRuntime";

export const js_ctx_provideInitial = (f) => () => f(IncrementalAdditions());

export const js_ctx_atSym = (k) => (ctx) => ctx.getVal(k);

export const js_ctx_setAtSym = (k) => (ctx) => (v) => ctx.setVal(k, v);

export const js_ctx_provideInitialFrom = (ctx) => (f) => () => f(ctx);

export const js_ctx_initReaderAt = (ctxPartial) => (m) => (ctx) =>
  m(ctx.unionVals(ctxPartial));

export const js_ctx_mkExceptAt = () => {
  const LocalErrorClass = class LocalError extends Error {
    constructor(e) {
      super("");
      this.e = e;
    }
  };
  const thrower = (e) => {
    throw new LocalErrorClass(e);
  };
  const completer = (e) => {
    if (e instanceof LocalErrorClass) {
      return e.e;
    }
    throw e;
  };
  const mapper = (f) => (e) =>
    e instanceof LocalErrorClass ? new LocalErrorClass(f(e.e)) : e;
  return { thrower, completer, mapper };
};

export const js_ctx_unwrapErrorAt = (exc) => exc.completer;

export const js_ctx_throwAt = (k) => (e) => (ctx) => ctx.getVal(k).thrower(e);

export const js_ctx_throw = (e) => (exc) => () => exc.thrower(e);

export const js_ctx_mapErrorAt = (isA) => (k) => (f) => (thR) => (ctx) => {
  const mapFn = ctx.getVal(k).mapper(f);
  if (isA) {
    return thR(ctx).catch(mapFn);
  }
  try {
    return thR(ctx);
  } catch (e) {
    throw mapFn(e);
  }
};

export const js_ctx_clone = (cloners) => (ctx) =>
  IncrementalMap((v, k) => cloners[k](v), ctx);
