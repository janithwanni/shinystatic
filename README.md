# shinystatic

Turn a Shiny app into a folder of static files that runs entirely in the
browser, then put that folder on any static host: GitHub Pages, Cloudflare
Pages, Netlify or an S3 bucket. No R server is involved.

shinystatic builds on [shinylive](https://posit-dev.github.io/r-shinylive/)
and [webR](https://docs.r-wasm.org/webr/). It also handles apps that
shinylive alone cannot export:

- **Packages with no WebAssembly build.** Pure-R packages are shipped as
  they are, including your own unpublished ones and GitHub ones. Packages
  with compiled code are built for WebAssembly in Docker.
- **rJava, reticulate and V8.** Apps that use them run unchanged, on runtimes
  in the page: a JVM in WebAssembly ([CheerpJ](https://cheerpj.com/)),
  Python ([Pyodide](https://pyodide.org/)) and the browser's own JavaScript
  engine. Calls are synchronous, as on a desktop, so the app's code and its
  packages need no changes.
- **Large data.** Data files can be served next to the app and downloaded
  only when R first reads them. Files over the host's per-file limit are
  split into parts.
- **Packages loaded indirectly.** The build runs the app once natively to
  find the packages it loads indirectly, so they are bundled too.
- **What cannot work.** Before anything is exported, it reports what cannot
  run in a browser, and why.

## Quick start

With [rx](https://opensource.posit.co/blog/2026-07-23_ir-0-1-0/#running-r-package-tools-with-rx)
there is nothing to install into your own R library. Install ir, which
provides rx:

```sh
uv tool install r-lib-ir
```

Then, from the folder that holds your app:

```sh
rx --from local::path/to/shinystatic shinystatic assess myapp
rx --from local::path/to/shinystatic shinystatic export myapp -o site
rx --from local::path/to/shinystatic shinystatic serve site
```

- `assess` reports what would stop the app or limit it. It exports nothing.
- `export` writes `site/myapp/`, plus one shared copy of shinylive and the
  packages. Export more apps into the same folder, or several at once with
  `export app1 app2 -o site`. `--clean` empties the folder first.
- `serve` serves the folder on <http://localhost:8008>. shinylive needs a
  service worker, which browsers allow only on https and on localhost, so
  opening `index.html` from disk does not work.
- `export` and `assess` exit with status 1 when an app is blocked, so they
  can run in CI.

From R the same commands are functions:

```r
pak::pak("local::path/to/shinystatic")
shinystatic::assess("myapp")
shinystatic::export("myapp", dest = "site")
shinystatic::serve("site")
```

Upload the `site` folder to any static host that serves it over https.

## What you need

- **R 4.1 or later.** Packages are installed into the build's own library,
  not into yours (see [Settings](#settings)).
- **git** (recommended). Inside a git repository, only the files git would
  commit are shipped.
- **Node.js, npm and Google Chrome** (optional). They are used for the native
  run that finds packages the app loads indirectly. The first run installs
  `playwright-core` into the work folder. Without them, the build skips this
  step, and you may need to list such packages yourself under `port: hints:`.
- **Docker** (only for packages with compiled code that have no WebAssembly
  build).

## What is shipped

Everything shipped is public: anyone can download the app's files. So the
build is careful about what it copies:

1. Inside a git repository, only what git would commit is copied. Your
   `.gitignore` keeps caches, outputs and keys out.
2. These files are never copied: `.Renviron`, `.env*`, `.Rprofile`,
   `.httr-oauth`, `.netrc`, `*.pem`, `*.key`, `credentials*.json`, `.RData`,
   `.Rhistory`, `.git`, `rsconnect/`, `renv/` and `.Rproj.user/`.
3. Local paths and your user name are removed from the shipped copies of your
   packages. The export warns about any public file that still has your
   home folder's path in it.

All app files go into one `app.json`, which is downloaded before the app
starts and must fit the host's per-file limit (25 MiB by default). Large
data files belong under `files: serve:`, or `files: mount:` when they are
outside the repository (see below).

## `_shinystatic.yml`

Most apps need no settings. An app that does gets a `_shinystatic.yml` next
to its `app.R`, and the file itself is never shipped. Every key is optional:

```yaml
id: my-app              # the folder name in the site (default: from the app's folder name)
title: My app

install:                # packages to install before the build, as pak refs
  - local::~/R/mypkg
  - me/helperpkg@v2

files:
  include: [R/**, "data/*.rds"]   # ship only these (plus app.R, ui.R, server.R, global.R)
  exclude: ["data-raw/**"]        # or drop these.  * stays in a folder, ** crosses folders
  serve: ["data/**"]              # served next to the app, downloaded when first read
  mount:                          # data outside the repository, served the same way
    - { from: cache/tiles/, to: data/tiles/ }
  placeholder: [data/big.osm.pbf] # an empty file at this path (the app checks it exists)

runtimes:               # see "rJava, reticulate and V8"; usually found automatically
  rJava:
    options:
      version: 8
      java_files: { data/graph: /files/graph }

port:                   # for apps that need changes to run in a browser
  prebuild: port/snapshot.R       # an R script run natively at build time (gets STAGE_DIR)
  overlay: port/overlay           # files copied over the app's own
  hints: [plotly]                 # packages loaded indirectly, bundled too

trace: false            # skip the native run that finds indirectly loaded packages
```

Relative paths resolve against the app's folder. R still sees a served or
mounted file at its usual path, so `readRDS("data/x.rds")` and
`sf::read_sf()` work unchanged. The browser downloads it the first time R
reads it.

## rJava, reticulate and V8

The build turns each of these on when the app uses it, directly or through
one of its packages. In the browser, a stand-in package (a *shim*) with the
same name, functions and arguments takes the real package's place. It passes
each call to a runtime in the page.

### rJava: a JVM in the page

```r
library(rJava)
.jinit()
.jaddClassPath("java/greeter.jar")
g <- .jnew("hello.Greeter", "world")
.jcall(g, "S", "greet")
J("java.lang.Math")$max(2, 7)
```

- **Supported calls.** The JVM is OpenJDK running on CheerpJ, and loads the
  same jars as on your desktop. The shim covers `.jinit`, `.jnew`, `.jcall`,
  `.jfield`, `.jarray`, `.jevalArray`, `.jcast`, `.jnull`, `J()`, `$` on
  objects and classes, `.jpackage` and `.jaddClassPath`. Java exceptions
  become R errors, with the exception's class name in the error's class.
- **Jars.** They are found for you: the `java/` folder of every package that
  uses rJava, and any `.jar` path in the app's code. They are served next to
  the app and put on the class path. Jars over the per-file limit are split.
- **Files Java reads.** List them under `runtimes: rJava: options: java_files:`,
  mapping the app's path to a path in the JVM. `/files/...` is writable, for
  libraries that write lock files or caches.
- **Start-up.** The JVM starts while webR loads. Its first call takes about
  15 to 30 seconds on a laptop.
- **Not supported.** Native libraries (JNI), sockets, processes, and file
  paths outside the JVM's own file system.
- **Licence.** CheerpJ is free to use under its Community licence, which
  requires a visible "Built with CheerpJ" notice. The export adds a small
  link to the page of each app that uses it. The CheerpJ runtime loads from
  Leaning Technologies' CDN, so these apps need to be online. Check
  [CheerpJ's licence terms](https://cheerpj.com/) for your use, and
  especially before self-hosting the runtime.

### reticulate: Python with Pyodide

```r
library(reticulate)
np <- import("numpy")
np$mean(c(1, 2, 3.5))
source_python("stats.py")
```

- **Packages.** They are read from the app's code: `import("x")` and
  `py_require("x")` in R, and `import x` or `from x import y` in `.py` files.
  To set them yourself, use `runtimes: reticulate: options: packages:`.
- **Pyodide builds only.** Only packages with a
  [Pyodide build](https://pyodide.org/en/stable/usage/packages-in-pyodide.html)
  work. `py_install()` and `pip` cannot run in the page.
- **Self-hosted.** Python and its packages are copied from the shinylive
  assets and served with the app.
- **Not supported.** R functions cannot be passed to Python.

### V8: the browser's JavaScript engine

```r
ctx <- V8::v8()
ctx$eval("var x = [1, 2, 3].map(v => v * 2)")
ctx$get("x")
```

- **Why a shim.** V8's own WebAssembly build needs a cross-origin-isolated
  page, which shinylive pages are not. So the shim runs the JavaScript on the
  webR worker's own engine.
- **Not supported.** All contexts share one global scope. `await = TRUE`,
  raw vectors and the console are also unsupported.

## Settings

| Option | Default | What it sets |
|---|---|---|
| `shinystatic.workdir`, or env `SHINYSTATIC_WORKDIR` | `tools::R_user_dir("shinystatic", "cache")` | where staged apps, caches and builds go |
| `shinystatic.lib` | `<workdir>/lib` | the library the apps' packages are installed into |
| `shinystatic.config` | `inst/config.yml` | pinned versions and host limits: a list or a YAML file of the same shape |

For a host with a different per-file limit, set it in R:

```r
options(shinystatic.config = list(limits = list(max_file_mib = 100)))
```

## What cannot run in a browser

`assess` names these and says why:

- system calls and processes;
- database drivers and sockets;
- packages that need system libraries with no WebAssembly build;
- files over the host's limits;
- Java, Python or JavaScript features the runtimes lack (see above).

Some of these can be worked around with `port:`. Snapshot a database at
build time with `prebuild:`, or replace a server-only function with
`overlay:`.

## Versions

Each release pins the shinylive R package (0.5.0), its web assets (0.10.12),
webR (0.6.0, R 4.6), CheerpJ 5.0 and Pyodide 0.27.7. The patches to
shinylive's JavaScript are checked against those versions.
