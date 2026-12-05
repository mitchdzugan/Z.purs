import { curry, pureUnion } from "@dz-ssbm/zRuntime";

export const js_ctx_toCloners = (rawClonerFns) => rawClonerFns;

export const js_ctx_unionCloners = curry(pureUnion);
