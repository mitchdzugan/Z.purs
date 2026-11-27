const enq = (q, v) => {
  const node = { v, n: null };
  q[0] = q[0] || node;
  q[1] && (q[1].n = node);
  q[1] = node;
};
const deq = (q) => {
  q[0] = q[0].n;
  q[1] = q[0] && q[1];
};

export const js_new_asyncIt = () => {
  let isDone = false;
  let q = [null, null];
  let nextPromise, currResolver, currRejecter;
  const refreshNextPromise = () =>
    new Promise((resolve, reject) => {
      currResolver = () => resolve();
      currRejecter = () => reject();
    });
  nextPromise = refreshNextPromise();
  const next = async () => {
    while (!q[0]) {
      if (isDone) {
        return { done: true };
      }
      await nextPromise;
    }
    const { v } = q[0];
    deq(q);
    return { done: false, value: v };
  };
  const mkIt = () => ({ next });
  const complete = async () => {
    isDone = true;
    currResolver();
  };
  const emit = (v) => async () => {
    if (isDone) {
      return;
    }
    enq(q, v);
    const resolve = currResolver;
    nextPromise = refreshNextPromise();
    resolve();
  };
  return { emit, complete, mkIt };
};

export const js_rawAsyncIt_next = (rawIt) => () => rawIt.next();

export const js_rawAsyncIt_start = (mkIt) => mkIt;
