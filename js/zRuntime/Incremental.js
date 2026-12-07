const BASE_INCREMENTAL = {
  getRef: () => [],
  size: 0,
};

class IncrementalGeneric {
  constructor(src) {
    this.src = src;
    this.refs = {};
    this.cachedSize = 0;
    this.size = src.size;
  }

  get isFullyCached() {
    return this.src == BASE_INCREMENTAL;
  }

  updateIsFullyCached() {
    this.src = this.cachedSize == this.size ? BASE_INCREMENTAL : this.src;
  }

  mapSrcRef(ref) {
    return ref;
  }

  getRef(k) {
    if (!this.isFullyCached && !this.refs[k]) {
      const ref = this.mapSrcRef(this.src.getRef(k), k);
      this.cachedSize += ref.length;
      this.updateIsFullyCached();
      this.refs[k] = ref;
    }
    return this.refs[k] || [];
  }

  getVal(k) {
    return this.getRef(k)[0];
  }
}

class IncrementalAdditionsClass extends IncrementalGeneric {
  constructor(src, additions) {
    super(src);
    for (const k in additions) {
      this.refs[k] = [additions[k]];
      this.cachedSize++;
      this.size += 1 - src.getRef(k).length;
    }
    this.updateIsFullyCached();
  }

  setVal(k, val) {
    return this.unionVals({ [k]: val });
  }

  unionVals(vals) {
    return new IncrementalAdditionsClass(this, vals);
  }
}

export function IncrementalAdditions(vals = {}) {
  return new IncrementalAdditionsClass(BASE_INCREMENTAL, vals);
}

class IncrementalMapClass extends IncrementalGeneric {
  constructor(src, f) {
    super(src);
    this.f = f;
  }

  mapSrcRef(ref, k) {
    return ref.map((v) => this.f(v, k));
  }
}

export function IncrementalMap(f, src) {
  return new IncrementalMapClass(src, f);
}
