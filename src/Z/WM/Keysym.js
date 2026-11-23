import * as ks from "@electron-wm/keysym";

export const js_keysym_fromName = (Nothing) => (Just) => (name) => {
  const res = ks.fromName(name);
  return res ? Just(res) : Nothing;
};
