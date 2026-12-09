// The runtime contract (runtimes/README.md) for the "js" backend. The V8 shim
// does not go through this module: it loads runtime.js with importScripts() and
// calls it synchronously, which an ES module's async call() cannot offer. This
// module exists so the backend has the same shape as every other one, and so a
// shim that is happy with async calls can use it.
const ensure = () => {
  if (!globalThis.__galleryJS) importScripts(new URL("./runtime.js", import.meta.url).href);
  return globalThis.__galleryJS;
};

export default {
  name: "js",

  async init(spec) {
    ensure();
    return { options: spec?.options ?? {} };
  },

  // method: "create" | "eval" | "validate" | "reset" | "destroy"; args as
  // runtime.js takes them, positionally.
  async call(handle, method, args) {
    const js = ensure();
    if (typeof js[method] !== "function") throw new Error(`js runtime: no method ${method}`);
    return JSON.parse(js[method](...(args ?? [])));
  },

  capabilities() {
    return { isolatedContexts: false, await: false, threads: false, network: true };
  },
};
