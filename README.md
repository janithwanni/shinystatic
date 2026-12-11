# shinystatic

Turn a Shiny app into a folder of static files that runs entirely in the
browser, then put that folder on any static host: GitHub Pages, Cloudflare
Pages, Netlify or an S3 bucket. No R server is involved.

shinystatic builds on [shinylive](https://posit-dev.github.io/r-shinylive/)
and [webR](https://docs.r-wasm.org/webr/). It also handles apps that
shinylive alone cannot export:

- **Packages with no WebAssembly build.** Pure-R packages are shipped as
  they are, including your own unpublished ones and GitHub ones. Packages
  with compiled code come from [R-universe](https://r-universe.dev)'s
  WebAssembly builds when one loads in webR, or are built for WebAssembly in
  Docker.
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

Guides: [Get started](https://janithwanni.github.io/shinystatic/articles/shinystatic.html),
[use cases](https://janithwanni.github.io/shinystatic/articles/use-cases.html), and
[how it compares with shinylive and Quarto Live](https://janithwanni.github.io/shinystatic/articles/comparison.html).

## Quick start

With [rx](https://opensource.posit.co/blog/2026-07-23_ir-0-1-0/#running-r-package-tools-with-rx)
there is nothing to install into your own R library. Install ir, which
provides rx:

```sh
uv tool install r-lib-ir
```

Then, from the folder that holds your app:

```sh
rx --from janithwanni/shinystatic shinystatic doctor
rx --from janithwanni/shinystatic shinystatic assess myapp
rx --from janithwanni/shinystatic shinystatic export myapp -o site
rx --from janithwanni/shinystatic shinystatic serve site
```

- `doctor` checks the tools the build uses (R, network access, git, Node.js,
  Chrome, Docker) and says how to get any that are missing.
- `assess` reports what would stop the app or limit it, each problem with a
  line saying what to do about it. It exports nothing.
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
pak::pak("janithwanni/shinystatic")
shinystatic::doctor()
shinystatic::assess("myapp")
shinystatic::export("myapp", dest = "site")
shinystatic::serve("site")
```

Upload the `site` folder to any static host that serves it over https
(GitHub Pages, Cloudflare Pages, Netlify, S3). Apps that use rJava need a host
that answers HTTP range requests, which these all do. To try a site the way
GitHub Pages serves a project site, under `/<repo>/`:

```r
shinystatic::serve("site", base = "/myrepo/")
```

Preview with `serve()` rather than a host's own development server:
`wrangler pages dev`, for one, does not answer range requests, so rJava apps
fail under it even though they work on Cloudflare Pages.

## What you need

- **R 4.2 or later** (the floor of shinystatic's own dependencies). The page
  runs webR's R (4.6) whatever R builds it. Packages that have no WebAssembly
  build are shipped as your R installed them, and pure-R packages installed
  under another R 4.x load in webR. The
  export warns when your R is newer than webR's, because a package built there
  may use functions that webR's R lacks. Packages are installed into the
  build's own library, not into yours (see [Settings](#settings)).
- **git** (recommended). Inside a git repository, only the files git would
  commit are shipped.
- **Node.js, npm and Google Chrome** (optional). They are used for the native
  run that finds packages the app loads indirectly. The first run installs
  `playwright-core` into the work folder. Without them, the build skips this
  step, and you may need to list such packages yourself under `port: hints:`.
- **Docker** (only for packages with compiled code that have no WebAssembly
  build on repo.r-wasm.org or R-universe, or whose R-universe build cannot
  load in webR).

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

4. A `DESCRIPTION` in the app's folder is shipped, and shinylive reads it.
   A package that only `DESCRIPTION` lists, that no code of the app loads,
   and that has no WebAssembly build (arrow for a `data-raw/` script, say) is
   left out of the shipped copy, so it doesn't stop the app. An app that
   calls `load_all()` keeps every package it lists.
5. R data files (`.rds`, `.rda`, `.RData`) are read once at build time. One
   that needs a package to load, which the app won't have in the browser,
   blocks the export: arrow's columns, for example, are ALTREP vectors that
   load as empty vectors without arrow.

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
  - local::../mypkg       # relative to the app's folder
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

A setting shinystatic does not know, such as a typo (`serv:`) or a setting in
the wrong section, is reported as a warning naming the setting you probably
meant. Relative paths resolve against the app's folder. R still sees a served or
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
  objects and classes (reading and assigning fields), `.jpackage`,
  `.jaddClassPath`, `.jsimplify`, `%instanceof%`, `.jmethods`,
  `.jconstructors`, `.jfields`, `.jfindClass`, `.jcheck`, `.jgetEx`,
  `.jthrow`, and the typed wrappers `.jfloat`, `.jlong`, `.jbyte`, `.jshort`
  and `.jchar`. Raw vectors become `byte[]`, rectangular Java arrays become
  matrices, and `jobjRef` is an S4 class, so packages such as RJDBC and xlsx
  work. Java exceptions become R errors, with the exception's class name in
  the error's class and the exception itself in `e$jobj`.
- **Jars.** They are found for you: the `java/` folder of every package that
  uses rJava, and any `.jar` path in the app's code. They are served next to
  the app and put on the class path. Jars over the per-file limit are split.
- **Files R and Java share.** A file path passed to Java is copied into the
  JVM, and a file Java writes there is copied back to R after the call. So
  `xlsx::write.xlsx(df, "out.xlsx")` and reading it back both work. To place
  files in the JVM yourself, list them under
  `runtimes: rJava: options: java_files:`, mapping the app's path to a path in
  the JVM. `/files/...` is writable, for libraries that write lock files or
  caches.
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
- **Self-hosted.** Python 3.14 (Pyodide 314) and its packages are copied
  from the shinylive assets and served with the app.
- **Plots.** matplotlib draws with its Agg backend, so save figures to files
  (`plt$savefig("plot.png")`) and show them with `renderImage()`.
- **Files.** Python sees R's files: R's home folder and `/tmp` are shared,
  and Python's working directory follows R's. A CSV R writes can be read by
  pandas, and the other way round.
- **Not supported.** R functions cannot be passed to Python.

### V8: JavaScript contexts in the page

```r
ctx <- V8::v8()
ctx$eval("var x = [1, 2, 3].map(v => v * 2)")
ctx$get("x")
ctx$eval("fetchSomething()", await = TRUE)
```

- **Why a shim.** V8's own WebAssembly build needs a cross-origin-isolated
  page, which shinylive pages are not. So each `v8()` context runs in a
  worker the page starts, and R calls it synchronously, as it calls the JVM.
- **As in V8.** Each context has its own global scope, and `$reset()` gives
  a fresh one. Promise callbacks run before a call returns, so packages that
  deliver results through them (rmapshaper) work, and `await = TRUE` waits
  for a Promise.
- **Not supported.** Raw vectors, the interactive console, and JavaScript
  calling back into R.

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

Packages with compiled code are looked for in R-universe before they are
built in Docker: in their own universe when they came from GitHub, then in
cran.r-universe.dev. To search other universes too (an organisation's, say):

```r
options(shinystatic.config = list(universes = list(
  "https://myorg.r-universe.dev", "https://cran.r-universe.dev"
)))
```

A build is used only if it is of the version you installed and its compiled
code will load in webR: some Fortran builds on R-universe need symbols that
are defined nowhere (2026-12), and those are built in Docker instead.

## What cannot run in a browser

`assess` names these and says why:

- system calls and processes;
- database drivers and sockets;
- packages that need system libraries with no WebAssembly build;
- files over the host's limits;
- Java, Python or JavaScript features the runtimes lack (see above).

Some of these can be worked around with `port:`. Snapshot a database at
build time with `prebuild:`, or replace a server-only function with
`overlay:`. arrow has no WebAssembly build that loads in webR; an app that
only reads parquet files with it can have them converted to `.rds` by a
`prebuild:` script, which reads them with `options(arrow.use_altrep = FALSE)`
set and points the staged app at the new files.

## Versions

Each release pins shinylive's web assets (0.11.0), and with them webR (0.6.0,
R 4.6) and Pyodide (314.0.7, Python 3.14), plus CheerpJ 5.0. It works with the
shinylive R package 0.5.0 or later: since shinylive 0.6.0 the assets would
otherwise follow the newest release, and the pin keeps a build the same from
one day to the next. To try other assets, set
`options(shinystatic.config = list(assets_version = "..."))`; the reticulate
runtime reads both the Pyodide of assets 0.11 and the older 0.27 of assets
0.10. shinylive's own files
ship unchanged: the pages come from shinystatic's template, whose script
registers shinystatic's service worker (shinylive's, plus shinystatic's
routes) and then loads shinylive.

## Tests

`tests/` holds the unit tests. `e2e/` exports a set of apps covering base R,
a local package, a compiled package from R-universe, rJava (with RJDBC and
xlsx), reticulate and V8 (with jsonvalidate, js and rmapshaper), lazily served
data files and an HTML dependency sent while the app runs (as
`leaflet::leafletProxy()` sends its plugins) into one site, then opens each in Chrome and checks what the app reports:

```sh
Rscript e2e/run.R e2e/site
cd e2e && npm install && node check.mjs site
node check.mjs site --base /myrepo/                         # under a subpath
node check.mjs site --url http://localhost:8008/myrepo/      # another server
node debug.mjs site rjava-hello                             # one app's console
```

The apps are exported from a copy outside the repository, because inside a
git repository shinystatic ships only what git would commit.

Both run in CI: `R CMD check` on Linux, macOS and Windows across R 4.2 to
R-devel, and the e2e suite on Linux, macOS and Windows.

## Roadmap

See the [roadmap](https://janithwanni.github.io/shinystatic/articles/roadmap.html)
for what is planned.
