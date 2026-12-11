# `pyodide` — Python for reticulate

`reticulate` has a WebAssembly build in the webR repository, but webR has no
Python for it to load, so every call fails. `shims/reticulate` replaces it with
reticulate's API over [Pyodide](https://pyodide.org) (CPython in WebAssembly)
running **inside the webR worker**.

```yaml
- id: my-app
  runtimes:
    reticulate:
      backend: pyodide
      options:
        packages: [numpy, pandas]     # Pyodide packages, loaded before the app starts
        # indexURL: https://cdn.jsdelivr.net/pyodide/v314.0.7/full/   # optional: not self-hosted
```

## How it works

- **Calls are synchronous**, as in reticulate. Pyodide runs in the same worker
  as R, so `py_run_string()`, `import("numpy")` and `np$mean(x)` are plain
  function calls through `webr::eval_js()`: nothing is polled, unlike the
  rJava shim over CheerpJ.
- **Only booting is asynchronous** (download, compile, load packages). The
  export carries `_gallery_boot.R`, and `app.R` runs the app's code only
  once it answers `"ready"`: until then it returns a stand-in app whose page
  reloads itself, which leaves the worker idle for Pyodide to boot. So an app
  can `import()` at its top level. Boot is ~1–8 s,
  depending on cache.
- **Self-hosted.** The builder copies Pyodide from the shinylive assets (the
  same distribution shinylive uses for Shiny for Python: 314.0.7, Python 3.14.2
  with assets 0.11.0; 0.27.7, Python 3.12.7 with assets 0.10.*) to
  `apps/shinylive/pyodide/`: the core (~14 MB) plus
  each listed package and its dependencies from `pyodide-lock.json`. numpy and
  pandas add ~8 MB. All apps share the folder.
- `runtime.js` (classic script, loaded with `importScripts()`) boots Pyodide
  and dispatches; `gallery.py` (run inside Pyodide) does the conversions and
  keeps the handle table; `index.js` is the usual contract module.

## Pyodide 314 in webR's classic worker

From 314 (Pyodide's versions follow CPython's since 0.28), Pyodide is an ES
module and refuses to start in a classic web worker, which webR's worker is.
It tells the two apart by probing `importScripts("data:text/javascript,")`.
What it actually needs is a dynamic `import()` of `pyodide.asm.mjs`, which
browsers also allow in classic workers. So `runtime.js` loads `pyodide.mjs`
with `import()` and, until `loadPyodide()` returns, refuses only that probe;
every other `importScripts()` call goes through. Pyodide does not support this,
so the reticulate apps in `e2e/` are the check that a new Pyodide still
allows it. With Pyodide 0.27 (assets 0.10.*), `runtime.js` loads the classic
`pyodide.js` with `importScripts()` as before: it picks by whether
`pyodide.asm.mjs` is in the folder.

## Conversions

As reticulate's table: length-1 vector ↔ scalar, longer vector → list, named
list ↔ dict, matrix/array ↔ `numpy.ndarray` (column-major), data.frame ↔
`pandas.DataFrame` (factors ↔ categoricals), `NULL` ↔ `None`, a homogeneous
Python list → atomic vector, tuple → list, `datetime` → `POSIXct` (naive taken
as UTC), `date` → `Date`. NaN/Inf cross intact; R's `NA` in a double becomes
NaN, as in reticulate. Anything else stays in Python and R gets a handle (`$`,
`[[`, calls, `py_to_r()`), released when R collects it. `convert = FALSE` works
as in reticulate.

## What it cannot do

| reticulate feature | In the bundle |
| --- | --- |
| R functions passed to Python (callbacks) | Refused: Python cannot call back into R here. |
| `py_install()`, `virtualenv_install()` of new packages | Refused: list packages in `gallery.yml`. `py_require()` checks they are loaded. |
| `use_python()`, `use_virtualenv()`, `use_condaenv()` | No-ops: there is one Python. `virtualenv_exists()` answers `TRUE`, so the usual "create if missing" code skips to it. |
| Packages that are not in Pyodide | Assessment blocks them (`runtime:pyodide-package`). Pure-Python code can be vendored next to the app and `source_python()`d or imported. |
| Threads, subprocesses, sockets | As Pyodide: none. |
| `py_capture_output()` | Prints are captured per call and shown in R; `capture.output()` collects them. |
