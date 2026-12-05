export const js_ctx_toCloners = (rawClonerFns) => rawClonerFns;

export const js_ctx_unionCloners = (clonersNew) => (clonersOld) => {
  const ProxySpec = {
    get: (store, k) => {
      console.log({ store, k });
      return (store[k] = store[k] || clonersNew[k] || clonersOld[k]);
    },
  };
  return new Proxy({}, ProxySpec);
};
