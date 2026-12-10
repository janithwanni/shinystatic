// The "js" backend: JavaScript contexts for the V8 shim (shims/V8).
//
// Each context is a worker of its own (js-context.js), so it has its own global
// scope, and its Promise jobs and callbacks run before a call answers. This
// module runs in js-worker.js, which the page starts (js-host.js) and the
// service worker forwards R's synchronous requests to (sw-runtime.js), as for
// the JVM. See README.md.
//
// call(handle, op, args) with op:
//   "create"              -> context number
//   "eval"  {ctx, src, mode, await} -> {ok, undef, console} or {error, console}
//   "validate" {src}      -> true or false
//   "reset" {ctx}         -> a fresh context under the same number
//   "destroy" {ctx}
// (`ctx`, not `id`: the service worker numbers each request with `id`.)

const CONTEXT = new URL("./js-context.js", import.meta.url);
const contexts = new Map();
let seq = 0;

function spawn() {
  const worker = new Worker(CONTEXT);
  const pending = new Map();
  let n = 0;
  worker.onmessage = (e) => {
    const done = pending.get(e.data.n);
    pending.delete(e.data.n);
    if (done) done(e.data);
  };
  // An error thrown later, outside any call (in a timer, say): the browser
  // console shows it, as V8 would print it.
  worker.onerror = (e) => console.warn("V8 (shim) context:", e.message);
  return {
    worker,
    ask(msg) {
      return new Promise((resolve) => {
        const k = ++n;
        pending.set(k, resolve);
        worker.postMessage({ ...msg, n: k });
      });
    },
  };
}

function context(id) {
  const ctx = contexts.get(id);
  if (!ctx) throw new Error("this V8 context no longer exists");
  return ctx;
}

export default {
  name: "js",

  async init(spec) {
    return { options: spec?.options ?? {} };
  },

  async call(handle, op, args = {}) {
    switch (op) {
      case "create":
        contexts.set(++seq, spawn());
        return seq;
      case "eval":
        return context(args.ctx).ask({ src: args.src, mode: args.mode, await: !!args.await });
      case "validate":
        try {
          new Function(args.src);
          return true;
        } catch {
          return false;
        }
      case "reset":
        context(args.ctx).worker.terminate();
        contexts.set(args.ctx, spawn());
        return true;
      case "destroy":
        contexts.get(args.ctx)?.worker.terminate();
        contexts.delete(args.ctx);
        return true;
      default:
        throw new Error(`js runtime: no op ${op}`);
    }
  },

  capabilities() {
    return { isolatedContexts: true, await: true, threads: false, network: true };
  },
};
