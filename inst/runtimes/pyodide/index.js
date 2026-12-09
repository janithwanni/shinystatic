// The runtime contract (runtimes/README.md) for the "pyodide" backend. The
// reticulate shim does not go through this module: it loads runtime.js with
// importScripts() and calls it synchronously once Pyodide has booted. This
// module gives the backend the same shape as the others.
const ensure = () => {
  if (!globalThis.__galleryPy) importScripts(new URL("./runtime.js", import.meta.url).href);
  return globalThis.__galleryPy;
};

export default {
  name: "pyodide",

  // spec.options: { packages: [...], indexURL: "<Pyodide folder URL>" }
  async init(spec) {
    const py = ensure();
    const opts = spec?.options ?? {};
    const indexURL = opts.indexURL ?? new URL("../pyodide/", self.location.href).href;
    py.boot(indexURL, opts.packages ?? [], new URL("./gallery.py", import.meta.url).href);
    while (py.state() === "pending") await new Promise((r) => setTimeout(r, 50));
    if (py.state() !== "ready") throw new Error(py.state());
    return { indexURL };
  },

  // method: an op of gallery.py ("run", "eval", "import", "call", ...), args its payload.
  async call(handle, method, args) {
    const out = JSON.parse(ensure().op(method, JSON.stringify(args ?? {})));
    if (out.error) throw new Error(out.error);
    return out.ok;
  },

  capabilities() {
    return { threads: false, sockets: false, subprocess: false, rCallbacks: false, nativeWheels: "pyodide-built only" };
  },
};
