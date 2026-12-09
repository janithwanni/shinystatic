// The "js" runtime: JavaScript contexts for the V8 shim (shims/V8), run by the
// JS engine the webR worker already has. A classic script, loaded with
// importScripts(), because the shim needs it synchronously: every V8 call is
// synchronous in R, and here it can be: eval_js() answers at once and nothing
// waits for a network or another thread.
//
// What it cannot do, compared with the real V8 package:
//   - contexts share ONE global scope (the worker's): there is no way to make a
//     fresh JavaScript realm synchronously inside a worker. reset() removes the
//     globals a context added, which covers the usual use;
//   - no waiting on a Promise (await = TRUE): the worker cannot block;
//   - no console() REPL, no raw vectors / typed arrays.
// Every op answers JSON: {"ok": value} or {"error": "<Name>: <message>"}.
globalThis.__galleryJS = globalThis.__galleryJS || (function () {
  const geval = (0, eval);   // indirect: global scope, as a V8 context evaluates
  if (typeof globalThis.global === "undefined") globalThis.global = globalThis;
  const contexts = new Map();
  let seq = 0;

  const fail = (e) => JSON.stringify({
    error: (e && e.name ? e.name + ": " : "") + ((e && e.message) || String(e)),
  });

  // Run fn for a context: record the globals it adds (for reset) and what it
  // writes to the console (the real V8 prints console.log in R).
  const within = (id, fn) => {
    const ctx = contexts.get(id);
    if (!ctx) throw new Error("this V8 context no longer exists");
    const before = new Set(Object.getOwnPropertyNames(globalThis));
    const lines = [];
    const saved = {};
    for (const k of ["log", "info", "warn", "error"]) {
      saved[k] = console[k];
      console[k] = (...a) => lines.push(a.map((x) => (typeof x === "string" ? x : JSON.stringify(x))).join(" "));
    }
    try {
      return { value: fn(), console: lines };
    } finally {
      for (const k of Object.keys(saved)) console[k] = saved[k];
      for (const k of Object.getOwnPropertyNames(globalThis)) if (!before.has(k)) ctx.added.add(k);
    }
  };

  return {
    create() {
      contexts.set(++seq, { added: new Set() });
      return JSON.stringify({ ok: seq, contexts: contexts.size });
    },
    // mode "string": String(result), as V8's ctx$eval(); "json": the result
    // through JSON.stringify, as ctx$get() and ctx$call() read it.
    eval(id, src, mode) {
      try {
        const r = within(id, () => geval(src));
        let ok;
        if (mode === "json") ok = r.value === undefined ? null : JSON.stringify(r.value);
        else ok = String(r.value);
        return JSON.stringify({ ok, undef: r.value === undefined, console: r.console });
      } catch (e) {
        return fail(e);
      }
    },
    validate(src) {
      try {
        new Function(src);
        return JSON.stringify({ ok: true });
      } catch (e) {
        return JSON.stringify({ ok: false });
      }
    },
    reset(id) {
      const ctx = contexts.get(id);
      if (!ctx) return JSON.stringify({ ok: false });
      for (const k of ctx.added) {
        try { delete globalThis[k]; } catch (e) { /* not configurable */ }
        if (k in globalThis) { try { globalThis[k] = undefined; } catch (e) { /* read-only */ } }
      }
      ctx.added.clear();
      return JSON.stringify({ ok: true });
    },
    destroy(id) {
      contexts.delete(id);
      return JSON.stringify({ ok: true });
    },
  };
})();
