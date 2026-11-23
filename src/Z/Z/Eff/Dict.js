export const js_dict_fresh = (toKeys) => () => ({
  toKeys,
  data: {},
  size: 0,
  fullSize: 0,
});

export const js_dict_freeze = (dict) => {
  dict.frozen = true;
  return dict;
};

const effEnsureUnfrozen = (f) => (dict) => () => {
  if (dict.frozen) throw new Error("operating on frozen dict");
  return f(dict);
};

export const js_dict_insert = (k) => (v) =>
  effEnsureUnfrozen((dict) => {
    const keys = dict.toKeys(k);
    function insLoop(data, keysInd) {
      const keysEl = keys[keysInd];
      if (!keysEl) {
        const added = data.f == 1 ? 0 : 1;
        data.f = 1;
        data.v = v;
        return [added, added];
      }
      const { s, k } = keysEl;
      const dataSWas = data[s];
      data[s] = dataSWas || [{}, 0, 0, k];
      const [locAdded, fullAdded] = insLoop(data[s][0], keysInd + 1);
      data[s][1] += locAdded;
      data[s][2] += fullAdded;
      return [!dataSWas && locAdded ? 1 : 0, fullAdded];
    }
    const [locAdded, fullAdded] = insLoop(dict.data, 0);
    dict.size += locAdded;
    dict.fullSize += fullAdded;
  });

export const js_dict_remove = (pkeys) =>
  effEnsureUnfrozen((dict) => {
    const numKeys = pkeys.length;
    function remLoop(data, keysInd, clearData) {
      const s = pkeys[keysInd];
      if (keysInd >= numKeys) {
        return clearData();
      }
      const dataSWas = data[s];
      if (!dataSWas) {
        return [0, 0];
      }
      const [locRm, fullRm] = remLoop(dataSWas[0], keysInd + 1, () => {
        dataSWas[0] = {};
        return [dataSWas[1], dataSWas[2]];
      });
      dataSWas[1] -= locRm;
      dataSWas[2] -= fullRm;
      return [dataSWas[1] == 0 ? 1 : 0, fullRm];
    }
    const [locRm, fullRm] = remLoop(dict.data, 0, () => {
      dict.data = {};
      return [dict.size, dict.fullSize];
    });
    dict.size -= locRm;
    dict.fullSize -= fullRm;
  });

const dataDig = (keys) => (dict) => (defaultVal) => (completer) => {
  let data = dict.data;
  let size = dict.size;
  let fullSize = dict.fullSize;
  for (const s of keys) {
    [data, size, fullSize] = data[s] || [];
    if (!data) {
      return defaultVal;
    }
  }
  return completer(data, size, fullSize);
};

function entriesDataLoop(mapFst, mkTuple, data) {
  if (data.f == 1) {
    return [true, [data.v]];
  } else {
    const wrappedEls = Object.values(data).flatMap((next) => {
      const [wasHead, els] = entriesDataLoop(mapFst, mkTuple, next[0]);
      return els.map(wasHead ? mkTuple(next[3]) : mapFst(mkTuple(next[3])));
    });
    return [false, wrappedEls];
  }
}

export const js_dict_entriesAt =
  (mapFst) => (mkTuple) => (pkeys) => (dict) => () =>
    dataDig(pkeys)(dict)([])(
      (data) => entriesDataLoop(mapFst, mkTuple, data)[1],
    );

export const js_dict_headSizeAt = (pkeys) => (dict) => () =>
  dataDig(pkeys)(dict)(0)((_data, size) => size);

export const js_dict_sizeAt = (pkeys) => (dict) => () =>
  dataDig(pkeys)(dict)(0)((_data, _size, fullSize) => fullSize);

export const js_dict_keysAt = (pkeys) => (dict) => () => {
  return dataDig(pkeys)(dict)([])((data) =>
    data.f == 1 ? [undefined] : Object.values(data).map((dataAt) => dataAt[3]),
  );
};

export const js_dict_log = (dict) => () => {
  console.log(JSON.stringify(dict));
};
