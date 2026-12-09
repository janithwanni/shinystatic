# `js` — JavaScript for the V8 package

`V8` has a WebAssembly build in the webR repository, but it does not run on the
gallery's pages: it talks to a Web Worker with webR's synchronous
`postMessage(msg, {async: false})`, which only exists when the page is
cross-origin isolated (`SharedArrayBuffer`). The gallery ships no COOP/COEP
headers, so the build fails at the first call (`reading 'cmd'` in the worker,
`reading 'error'` in webR). Checked 2026-12-08, V8 8.2.0, webR 0.6.0.

The webR worker has a JavaScript engine of its own, and `webr::eval_js()` is
synchronous. So `shims/V8` evaluates JavaScript right there, with the same API
(`v8()`, `$eval`, `$get`, `$assign`, `$call`, `$source`, `$validate`, `$reset`,
`JS()`), all synchronous. `runtime.js` is that layer, loaded with
`importScripts()`; `index.js` is the usual contract module.

```yaml
- id: my-app
  runtimes:
    V8: { backend: js }
```

## What it cannot do

| V8 feature | In the bundle |
| --- | --- |
| Separate contexts | **Shared**: every `v8()` evaluates in the worker's global scope. A second context works but sees the first one's globals; `$reset()` removes the globals a context added. The shim warns once when a second context is made. |
| `await = TRUE` | Refused: waiting on a Promise would block the worker. |
| `console.log` | Collected during the call and printed in R, as V8 does. Logs from callbacks that run later go to the browser console. |
| `$console()` | Refused (no interactive console). |
| Raw vectors / typed arrays | Refused. |
| `console.r.call()` / `console.r.get()` (JS calling R) | Not available. |
| Network, `fetch` | Whatever the browser allows (CORS). |
