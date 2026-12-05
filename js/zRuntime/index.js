export function RefLookup(src = {}) {
  const res = {};
  for (const k in src) {
    res[k] = [src[k]];
  }
  return res;
}

export function pureUnion(rl1, rl2) {
  const ProxySpec = {
    get: (store, k) => {
      console.log("from @dz-ssbm/z-purs");
      console.log({ store, k });
      return (store[k] = store[k] || rl1[k] || rl2[k]);
    },
  };
  return new Proxy({}, ProxySpec);
}

export function curry(f) {
  return (a) => (b) => f(a, b);
}
