export * from "./Incremental.js";

export function pureUnion(r1, r2) {
  return new Proxy({}, { get: (st, k) => (st[k] = st[k] || r1[k] || r2[k]) });
}

export function curry(f) {
  return (a) => (b) => f(a, b);
}
