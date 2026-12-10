# `js` — JavaScript for the V8 package

`V8` has a WebAssembly build in the webR repository, but it does not run on
shinylive pages: it talks to a Web Worker with webR's synchronous
`postMessage(msg, {async: false})`, which only exists when the page is
cross-origin isolated (`SharedArrayBuffer`). shinylive pages are not, so the
build fails at the first call (`reading 'cmd'` in the worker, `reading 'error'`
in webR). Checked 2026-12-08, V8 8.2.0, webR 0.6.0.

So `shims/V8` keeps V8's API (`v8()`, `$eval`, `$get`, `$assign`, `$call`,
`$source`, `$validate`, `$reset`, `JS()`), and runs the JavaScript in workers
the page starts. Calls reach them the way rJava's reach the JVM:

```
webR worker (R)               service worker                js worker (js-worker.js)      one worker per v8()
ctx$eval(...)  ── sync XHR ─▶ POST …/__js/<token> ── port ─▶ index.js: call("eval") ───▶ js-context.js
               ◀─ response ── (sw-runtime.js)    ◀───────── {ok, undef, console}  ◀────  eval, then one task turn
```

| File | Role |
| --- | --- |
| `js-host.js` | Added to the app's page. Makes a page token, starts `js-worker.js`, and hands the service worker a `MessagePort` to it. |
| `js-worker.js` | Answers requests on that port with `index.js`. |
| `index.js` | The runtime contract: `create`, `eval`, `validate`, `reset`, `destroy`. Keeps one context worker per `v8()`. |
| `js-context.js` | One context. Evaluates in its own global scope, waits one task turn so pending Promise jobs and callbacks run, and answers with the result and what was logged. |
| `../sw-runtime.js` | Shared with the JVM: answers `POST …/__js/<token>` over that token's port. |

Lines at the top of `app.R` set `SHINYSTATIC_JS` to the page's endpoint,
from the token in webR's address (`runtime_bridge_lines()` in `R/served.R`).

## Compared with V8

| V8 feature | In the browser |
| --- | --- |
| Separate contexts | Yes: each `v8()` is its own worker, with its own global scope. `$reset()` replaces the worker. A context R garbage-collects is stopped. |
| Promise jobs after each call | Yes: the context waits one task turn before it answers, so `Promise.then()` callbacks and libraries that answer through them (rmapshaper) have run. |
| `await = TRUE` | Yes: a returned Promise is awaited. |
| `console.log` | Collected during the call and printed in R, as V8 does. Logs from timers that fire later go to the browser console. |
| `$console()` | Refused (no interactive console). |
| Raw vectors / typed arrays | Refused. |
| `console.r.call()` / `console.r.get()` (JS calling R) | Not available. |
| Network, `fetch` | Whatever the browser allows (CORS). |
| Speed | One round trip per call, about a millisecond on top of the JavaScript. |
