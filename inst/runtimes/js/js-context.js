// One V8 context: a worker of its own, so each context has its own global scope,
// as each V8 context does. Started by index.js (in js-worker.js), one per v8().
//
// After every evaluation it waits one task turn before answering. The real V8
// runs pending jobs (Promise callbacks) after each call; waiting here lets them
// run too, so a result a library delivers through a Promise or callback is in
// place when R reads it (rmapshaper works this way).
//
// Message in:  {n, src, mode: "string" | "json", await}
// Message out: {n, ok, undef, console} or {n, error, console}
"use strict";

const geval = (0, eval); // indirect: global scope, as a V8 context evaluates
if (typeof self.global === "undefined") self.global = self;

let lines = null; // console output of the current call, printed by R
const show = (x) => {
  if (typeof x === "string") return x;
  try {
    return JSON.stringify(x);
  } catch {
    return String(x);
  }
};
for (const k of ["log", "info", "warn", "error", "debug"]) {
  const original = console[k].bind(console);
  console[k] = (...a) => (lines ? lines.push(a.map(show).join(" ")) : original(...a));
}

const turn = () => new Promise((resolve) => setTimeout(resolve, 0));

self.onmessage = async (e) => {
  const m = e.data;
  lines = [];
  let out;
  try {
    let value = geval(m.src);
    if (m.await && value && typeof value.then === "function") value = await value;
    await turn();
    out = {
      ok: m.mode === "json" ? (value === undefined ? null : JSON.stringify(value)) : String(value),
      undef: value === undefined,
    };
  } catch (err) {
    await turn();
    out = { error: (err && err.name ? err.name + ": " : "") + ((err && err.message) || String(err)) };
  }
  out.console = lines;
  lines = null;
  self.postMessage({ n: m.n, ...out });
};
