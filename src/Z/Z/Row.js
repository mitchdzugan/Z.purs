export const js_row_newPartialRec = () => ({});
export const js_row_partialRecInj = (k) => (v) => (rec) => () => {
  rec[k] = v;
  return rec;
};
