class ThenableSync {
  constructor(v) {
    this.v = v;
  }

  then(f) {
    const res = f(this.v);
    return res instanceof Promise ? res : Thenable(res);
  }
}

const _th = (th) => (f) =>
  th.then((a) => {
    const inner = f(a);
    return inner instanceof ThenableSync ? inner.v : inner;
  });

const Thenable = (v) => new ThenableSync(v);

const ensurePromise = (t) => (t instanceof Promise ? t : Promise.resolve(t.v));

export const js_thenableR_ask = (r) => r;

export const js_thenableR_sync = (r) => (thnblR) => thnblR(r).v;

export const js_thenableR_runA = (r) => (onDone) => (onE) => (thnblR) => () => {
  thnblR(r)
    .then((v) => onDone(v)())
    .catch((e) => onE(e)());
};

export const js_thenableR_asyncFromEff = (eff) => async () => eff();

export const js_thenableR_asyncFromEffPromise = (effP) => effP;

export const js_thenableR_parallel = (rt0) => (thnblRs) => (r) => {
  const isSync = !rt0();
  const ths = thnblRs.map((thnblR) => thnblR(r));
  return isSync ? ths : Promise.all(ths);
};

class NonError extends Error {
  name = "NonError";
  constructor(cause) {
    super("thrown value is not an instance of Error", { cause });
  }
}

export const js_thenableR_try = (rt0) => (Left) => (Right) => (thR) => (r) => {
  const toL = (e) => Left(e instanceof Error ? e : new NonError(e));
  if (!rt0()) {
    try {
      return Right(thR(r));
    } catch (caught) {
      return toL(caught);
    }
  }
  return thR(r).then(Right).catch(toL);
};

export const js_S_thenableR_map = (f) => (thR) => (r) => f(thR(r));

export const js_S_thenableR_apply = (fThnblR) => (vThnblR) => (r) =>
  fThnblR(r)(vThnblR(r));

export const js_S_thenableR_pure = (v) => () => v;

export const js_S_thenableR_bind = (vThnblR) => (fvThnblR) => (r) =>
  fvThnblR(vThnblR(r))(r);

export const js_S_thenableR_tailRecM = (useStep) => (nThR) => (a1) => (r) => {
  let a = a1;
  let ref = [];
  const useL = (ax) => () => (a = ax);
  const useD = (res) => () => (ref[0] = res);
  while (ref.length == 0) {
    useStep(useL)(useD)(nThR(a)(r))();
  }
  return ref[0];
};

export const js_A_thenableR_map = (f) => (thR) => (r) => thR(r).then(f);

export const js_A_thenableR_apply = (fThnblR) => (vThnblR) => (r) =>
  fThnblR(r).then((f) => vThnblR(r).then(f));

export const js_A_thenableR_pure = (v) => () => Promise.resolve(v);

export const js_A_thenableR_bind = (vThnblR) => (fvThnblR) => (r) =>
  vThnblR(r).then((v) => fvThnblR(v)(r));

export const js_A_thenableR_tailRecM =
  (useStep) => (nThR) => (a1) => async (r) => {
    let a = a1;
    let ref = [];
    const useL = (ax) => () => (a = ax);
    const useD = (res) => () => (ref[0] = res);
    while (ref.length == 0) {
      useStep(useL)(useD)(await nThR(a)(r))();
    }
    return ref[0];
  };

export const js_S_thenableR_toA = (thR) => async (r) => thR(r);
