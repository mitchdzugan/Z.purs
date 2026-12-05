export const js_ctx_provideInitial = (f) => () =>
  f({ x: {}, h: {}, s: { c: 0 } });

export const js_ctx_atSym = (k) => (ctx) => ctx.x[k];

export const js_ctx_setAtSym = (k) => (ctx) => (v) => ctx;

export const js_ctx_provideInitialFrom = (ctx) => (f) => () => f(ctx);

export const js_ctx_at = (focusCtx) => (ctx) => focusCtx(ctx.x);

export const js_ctx_clone = (cloners) => (ctx) => {
  let maxC = 0;
  let maxK = null;
  const resX = {};
  const resH = {};
  const ctxX = ctx.x;
  const ctxH = ctx.h;
  for (const k in cloners) {
    const v = ctxX[k];
    const { c } = ctxH[k];
    if (c > maxC) {
      maxC = c;
      maxK = k;
    }
    resX[k] = cloners[k](v);
    resH[k] = { c };
  }
  console.log({ maxC, maxK });
  return {
    h: resH,
    s: { c: maxC, k: maxK },
    x: resX,
  };
};

export const js_ctx_stackSize = (ctx) => ctx.s.c;

export const js_ctx_initReaderAt = (ctx) => (ctxPartial) => (m) => {
  for (const k in ctxPartial) {
    const v = ctxPartial[k];
    const cs = ctx.s;
    // console.log("AddR :: [", ctx.s.c, "] :: [", k, "]");
    const c = cs.c + 1;
    const cv = ctx.x[k];
    const ch = ctx.h[k];
    ctx.h[k] = { c, v: cv, w: ch };
    ctx.x[k] = v;
    ctx.s = { c, k, w: cs };
  }
  return m;
};

export const js_ctx_completeReaderAt = (cLim) => (ctx) => (pureRes) => {
  // console.log("PopR :: [", ctx.s.c, "] ::", { cLim });
  while (ctx.s.c > cLim) {
    // console.log("     :: [", ctx.s.c, "] :: [", ctx.s.k, "]");
    const k = ctx.s.k;
    ctx.s = ctx.s.w;
    ctx.x[k] = ctx.h[k].v;
    ctx.h[k] = ctx.h[k].w;
    if (!ctx.h[k]) {
      delete ctx.x[k];
      delete ctx.h[k];
    }
  }
  return pureRes;
};

export const js_ctx_mkExceptAt = (ctx) => {
  const localC = ctx.s.c + 1;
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
      while (ctx.s.c > localC) {
        ctx.x[ctx.s.k] = ctx.h[ctx.s.k].v;
        ctx.h[ctx.s.k] = ctx.h[ctx.s.k].w;
        ctx.s = ctx.s.w;
      }
      return e.e;
    }
    throw e;
  };
  const mapper = (f) => (e) =>
    e instanceof LocalErrorClass ? new LocalErrorClass(f(e.e)) : e;
  return { thrower, completer, mapper };
};

export const js_ctx_unwrapErrorAt = (k) => (ctx) => ctx.x[k].completer;

export const js_ctx_throwAt = (k) => (e) => (ctx) => ctx.x[k].thrower(e);

export const js_ctx_throw = (e) => (exc) => () => exc.thrower(e);

export const js_ctx_mapErrorAt = (isA) => (k) => (f) => (thR) => (ctx) => {
  const mapFn = ctx.x[k].mapper(f);
  if (isA) {
    return thR(ctx).catch(mapFn);
  }
  try {
    return thR(ctx);
  } catch (e) {
    throw mapFn(e);
  }
};
