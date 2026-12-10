# Runtimes

A browser has no JVM and no Python, and webR cannot run V8's WebAssembly
build in a shinylive page. A **runtime** supplies one of them in the page:

- **cheerpj**: a JVM;
- **pyodide**: Python;
- **js**: JavaScript contexts, each in a worker the page starts.

A **shim** (`../shims/<Package>/`) is the R side. It is an R package with the
same name, functions and arguments as the package it replaces, and it passes
each call to its runtime. The app's code stays untouched, and so do the
packages it uses: `library(rJava)` in the browser loads the shim.

| Shim | Default backend | How R reaches the runtime |
| --- | --- | --- |
| `rJava` | `cheerpj` | synchronous XHR → service worker → JVM worker (below) |
| `reticulate` | `pyodide` | Pyodide inside the webR worker: a plain function call |
| `V8` | `js` | synchronous XHR → service worker → js worker (see `js/README.md`) |

## How the build uses them

An app gets a runtime when it uses the package, directly or through one of
its packages (`implied_runtimes()`), or when it declares one:

```yaml
runtimes:
  rJava:                    # the shim's package name
    backend: cheerpj        # a folder here; defaults per shim (SHIM_BACKENDS)
    options:                # handed to the runtime as they are
      version: 8
      java_files: { data/graph: /files/graph }
```

For each app, the build then:

- ships the shim like any other local build, so it replaces the real package;
- copies `runtimes/<backend>/` next to the app, or only the files in its
  `SHIP` list when there is one;
- adds lines to the top of the app that set `GALLERY_RUNTIMES` (the URL of
  the runtimes folder) and `GALLERY_RUNTIME_<PACKAGE>` (the backend and
  options as JSON).

Backends that must boot before the app starts (`BOOT_BACKENDS`: `pyodide` and
`cheerpj`) get a `_gallery_boot.R`, and their `app.R` starts with a check:
while `_gallery_boot.R` answers `"pending"`, `app.R` returns a stand-in app
(`_shinystatic_wait.R`) whose page reloads itself until the runtimes are up,
then runs the app's code (`boot_wrap_lines()` in `R/shims.R`).

## cheerpj: synchronous rJava

rJava's API is synchronous, and CheerpJ's is asynchronous. The bridge makes
each call blocking without `SharedArrayBuffer`, so the page needs no
cross-origin isolation:

```
webR worker (R)                service worker                  JVM worker (CheerpJ)
.jcall(...)  ── sync XHR ──▶  POST …/__jvm/<token>  ── port ──▶  RJ.call(kind, …)
             ◀── response ──  (sw-runtime.js)         ◀────────  JSON result
```

| File | Role |
| --- | --- |
| `jvm-host.js` | Added to the app's page. Makes a page token, starts the JVM worker, reads `jvm.json` (written by the export: jars, files, Java version), and hands the service worker a `MessagePort`. If the service worker restarts and asks again (`runtime-port-wanted`), it sends a new port. |
| `../sw-runtime.js` | Part of the site's service worker (`shinystatic-sw.js`, see `inst/site/`), shared with the js runtime. Answers `POST …/__jvm/<token>` and `POST …/__js/<token>` over that token's port. It waits up to 15 s for a port, then answers 503. |
| `jvm-worker.js`, `index.js` | Boot CheerpJ, load the jars and files, and answer `status` and `call`. |
| `rj/rj.jar` | `shinystatic.RJ`: one generic entry point that uses reflection. |

The bridge was measured at 0.33 ms per call.

**The call protocol** (`RJ.java`). Every call takes strings and returns a JSON
string, because CheerpJ turns Java arrays into JS typed arrays that cannot
be passed back:

- **Kinds:** `new`, `static`, `invoke`, `field`, `sfield`, `class`, `member`
  and `release`.
- **Arguments:** typed JSON, `{t, v}` with `t` one of `D I J Z S null ref`, or
  an array type (`[D [F [I [J [Z [S`, or `[L` with a component class `c`).
- **Objects:** they stay in a handle table in Java, and R holds an id. When
  R's garbage collector frees an object, its id is released with the next
  call.
- **Access:** members are reached with `setAccessible`. Public methods of
  non-public classes are called through a public supertype.
- **Errors:** `{"ok": false, "error": "<class>: <message>"}`. The shim raises
  an R error classed by the exception's simple name.

**Files for Java.**

| Path in the JVM | What it is |
| --- | --- |
| `/app/` | the app folder over HTTP, read-only |
| `/str/` | files loaded from JavaScript before the first call, read-only for Java |
| `/files/` | writable. `java_files:` entries outside `/str` are copied here with Java (`RJ.copyFile`) |

**Rebuilding `rj.jar`** (Java 8 bytecode, for every CheerpJ version):

```sh
cd rj && javac --release 8 -d build src/shinystatic/RJ.java && jar cf rj.jar -C build . && rm -rf build
```

## pyodide and js

Both engines run inside the webR worker, so a call is synchronous once the
engine is up:

- **pyodide.** It loads from the app's `shinylive/pyodide/` folder: Pyodide's
  core plus the packages the app needs, copied from the shinylive assets.
  Booting is asynchronous, which is why `_gallery_boot.R` exists. See
  `pyodide/README.md`.
- **js.** `runtime.js` is loaded with `importScripts()`, which is synchronous
  in webR's classic worker. See `js/README.md`.

## Adding a runtime

1. Add a folder here with what the browser needs. If it also holds sources or
   tools, add a `SHIP` list of globs for the files to ship.
2. Add a shim in `../shims/<Package>/` with the real package's exported API.
   A shim should refuse loudly: an R error that names what is not supported,
   never a wrong answer.
3. Add the default backend to `SHIM_BACKENDS` (`R/shims.R`), and to
   `BOOT_BACKENDS` if the runtime must boot before the app.
4. Test it:
   - natively against the real package, where the protocol allows (see
     `dev/cheerpj/parity/` in the source repository);
   - in a page, with a fixture app whose output a probe reads.

## Licences

| Runtime | Licence |
| --- | --- |
| CheerpJ 5 | Community licence: a visible "Built with CheerpJ" notice, which the export adds to the app's page. The runtime loads from Leaning Technologies' CDN. Self-hosting it needs a paid licence. |
| Pyodide, CPython | MPL-2.0 and PSF; served from the shinylive assets |
| js | none: the browser's own engine |
