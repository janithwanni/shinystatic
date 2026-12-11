# Shims: pure-R packages that stand in for a package webR cannot install (rJava,
# reticulate) by talking to a runtime from runtimes/ (a JVM in wasm, Pyodide, the
# page's own JS engine). See runtimes/README.md for the contract.
#
# A shim is a normal R package whose source lives in shims/<Package>/, with the same
# package name, functions and arguments as the package it replaces. It is never
# installed into the project library: it is shipped to the browser like any other
# local build (ship_local_packages()), so `library(rJava)` inside webR resolves to it.
# Nothing here runs unless an app declares the shim under `runtimes:` in gallery.yml.

shims_dir <- function() ss_resource("shims")

# Shims the app needs but did not declare: rJava, reticulate or V8 used by the
# app or by one of its packages. None works in a browser without its runtime
# (V8 has a WebAssembly build, but it needs a cross-origin-isolated page, which
# shinylive's are not), so using one means using its shim.
implied_runtimes <- function(assessment, declared) {
  closure <- assessment$packages$closure %||% list()
  used <- vapply(closure, `[[`, "", "package")
  have <- names(SHIM_BACKENDS)[file.exists(file.path(shims_dir(), names(SHIM_BACKENDS), "DESCRIPTION"))]
  setdiff(intersect(used, have), declared)
}
runtimes_dir <- function() ss_resource("runtimes")

# `runtimes:` in gallery.yml is a map of shim name to its options:
#
#   runtimes:
#     rJava: { backend: cheerpj, jars: [...] }
#
# Options can also be nested under `options:`, since that is how the runtime spec
# reaches the shim. A bare entry (`rJava: ~`) uses the shim's default backend
# (SHIM_BACKENDS) and no options.
SHIM_BACKENDS <- c(rJava = "cheerpj", reticulate = "pyodide", V8 = "js")

normalise_runtimes <- function(x) {
  if (is.null(x) || !length(x)) return(list())
  if (!is.list(x)) stop("`runtimes:` must be a map of shim names")
  nms <- names(x) %||% rep("", length(x))
  if (any(!nzchar(nms))) stop("Every entry under `runtimes:` needs a name (the folder under shims/)")
  bad <- nms[!grepl("^[A-Za-z][A-Za-z0-9.]*$", nms)]
  if (length(bad)) stop("Runtime shim names must be R package names: ", paste(bad, collapse = ", "))
  out <- list()
  for (n in nms) {
    spec <- x[[n]]
    if (is.null(spec)) spec <- list()
    if (!is.list(spec)) stop("`runtimes: ", n, ":` must be a map of options")
    opts <- spec[setdiff(names(spec), c("backend", "options"))]
    if (!is.null(spec$options)) {
      if (!is.list(spec$options)) stop("`runtimes: ", n, ": options:` must be a map")
      opts <- c(spec$options, opts)
    }
    out[[n]] <- list(name = n, backend = spec$backend %||% (if (n %in% names(SHIM_BACKENDS)) SHIM_BACKENDS[[n]] else "cheerpj"), options = opts)
  }
  out
}

# The shim's DESCRIPTION, as a local-build candidate (see local_build_info()).
# Returns NULL when there is no such shim, so callers can fall back.
shim_info <- function(pkg) {
  dir <- file.path(shims_dir(), pkg)
  desc_file <- file.path(dir, "DESCRIPTION")
  if (!file.exists(desc_file)) return(NULL)
  desc <- tryCatch(read.dcf(desc_file), error = function(e) NULL)
  if (is.null(desc) || !all(c("Package", "Version") %in% colnames(desc))) return(NULL)
  list(ok = TRUE, kind = "shim", package = unname(desc[1, "Package"]),
       version = unname(desc[1, "Version"]), deps = desc_deps(desc), path = dir, shim = TRUE)
}

# What build_info() is to a local build, for anything assess or export needs to ship.
build_info <- function(pkg, cfg = read_config()) {
  s <- shim_info(pkg)
  if (!is.null(s)) return(s)
  local_build_info(pkg, cfg)
}

# Resolve the declared shims against the repository, so assessment can say what an app
# needs and whether the pieces are there.
resolve_runtimes <- function(runs) {
  if (!length(runs)) return(list())
  lapply(runs, function(r) {
    shim <- shim_info(r$name)
    bdir <- if (length(r$backend)) file.path(runtimes_dir(), r$backend) else NULL
    c(r, list(
      package = if (is.null(shim)) r$name else shim$package,
      shim_dir = if (is.null(shim)) NA_character_ else shim$path,
      shim_ok = !is.null(shim),
      backend_dir = if (is.null(bdir)) NA_character_ else bdir,
      backend_ok = if (is.null(bdir)) FALSE else file.exists(file.path(bdir, "index.js"))
    ))
  })
}

# Copy each declared backend next to the exported app, at apps/<id>/runtimes/<backend>/,
# so `runtimes/<backend>/index.js` is a plain relative URL from the app. The shim learns
# that URL from the prelude (see runtime_prelude() in served.R).
#
# A backend folder may hold more than the browser needs (sources, test harnesses,
# spikes); a SHIP file lists what is shipped, one glob per line.
runtime_ship_files <- function(dir) {
  files <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  ship <- file.path(dir, "SHIP")
  if (!file.exists(ship)) return(files)
  globs <- trimws(readLines(ship, warn = FALSE))
  globs <- globs[nzchar(globs) & !startsWith(globs, "#")]
  files[glob_match(files, globs)]
}

stage_runtimes <- function(runs, app_dir) {
  for (r in runs %||% list()) {
    if (is.na(r$backend_dir) || !dir.exists(r$backend_dir)) next
    to <- file.path(app_dir, "runtimes", r$backend)
    files <- runtime_ship_files(r$backend_dir)
    for (f in files) {
      from <- file.path(r$backend_dir, f)
      target <- file.path(to, f)
      if (file.exists(target) && file.mtime(target) >= file.mtime(from)) next
      dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
      file.copy(from, target, overwrite = TRUE)
    }
  }
  invisible(runs)
}

# ---- runtime jars over the per-file limit -----------------------------------
#
# A host caps one file at max_file_mib (Cloudflare: 25 MiB) and GraphHopper's
# uber-jar is 40.9 MiB. A JVM backend takes a class path of many jars, and a
# class is found in whichever jar holds it, so an oversized jar is repacked into
# <stem>.part0.jar, <stem>.part1.jar, ... and the class path lists them in its
# place. Backends that cannot take a class path are left alone (assessment
# still warns for those).
SPLIT_JAR_BACKENDS <- c("cheerpj")

# Repacks `jar` into parts under `out_dir`, each under `limit` bytes. Entries
# keep their order, so a package's classes stay together; the manifest goes in
# part 0. Signature files and INDEX.LIST are dropped: both describe the whole
# jar and would be wrong for a part. Cached by the jar's size and mtime.
split_jar <- function(jar, out_dir, limit) {
  stem <- sub("\\.jar$", "", basename(jar))
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  stamp <- file.path(out_dir, paste0(stem, ".stamp"))
  key <- paste(file.size(jar), format(file.mtime(jar), "%Y%m%d%H%M%OS3"), limit)
  cached <- list.files(normalizePath(out_dir), pattern = paste0("^", stem, "\\.part[0-9]+\\.jar$"),
                       full.names = TRUE)
  if (file.exists(stamp) && identical(readLines(stamp, warn = FALSE), key) && length(cached)) {
    return(cached[order(as.integer(sub(".*\\.part([0-9]+)\\.jar$", "\\1", cached)))])
  }
  unlink(cached)
  ents <- utils::unzip(jar, list = TRUE)
  ents <- ents[!grepl("/$", ents$Name), , drop = FALSE]
  drop <- grepl("^META-INF/([^/]+\\.(SF|DSA|RSA|EC)|INDEX\\.LIST)$", ents$Name, ignore.case = TRUE)
  ents <- ents[!drop, , drop = FALSE]
  manifest <- ents$Name == "META-INF/MANIFEST.MF"
  ents <- rbind(ents[manifest, , drop = FALSE], ents[!manifest, , drop = FALSE])

  tmp <- tempfile("jar-")
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  # The system unzip: R's internal one with `files =` is quadratic in the entry
  # count (GraphHopper's uber-jar: 9 minutes). Dropped entries are just not listed.
  dir.create(tmp)
  status <- system2("unzip", c("-q", "-o", shQuote(normalizePath(jar)), "-d", shQuote(tmp)))
  if (!identical(as.integer(status), 0L)) stop("unzip failed on ", basename(jar))
  n <- max(2L, ceiling(file.size(jar) / (0.85 * limit)))
  repeat {
    # Bins by uncompressed size: compression varies little between halves of
    # the same jar, and a part that still overflows just means one more part.
    bin <- pmin(n, 1L + floor(cumsum(ents$Length) / (sum(ents$Length) / n) - 1e-9))
    parts <- file.path(normalizePath(out_dir), sprintf("%s.part%d.jar", stem, seq_len(n) - 1L))
    unlink(parts)
    for (i in seq_len(n)) {
      list_file <- tempfile(fileext = ".txt")
      writeLines(ents$Name[bin == i], list_file)
      status <- withr::with_dir(tmp, system2("zip", c("-q", "-X", parts[i], "-@"), stdin = list_file))
      unlink(list_file)
      if (!identical(as.integer(status), 0L)) stop("zip failed while splitting ", basename(jar))
    }
    if (all(file.size(parts) <= limit)) break
    n <- n + 1L
  }
  writeLines(key, stamp)
  parts
}

# Replaces every mounted runtime jar over the limit with its parts, in the
# mounts (what is copied) and in the runtime options (what the prelude tells
# the backend to load). Returns `staged` updated.
split_runtime_jars <- function(app, staged, cfg = read_config()) {
  runs <- staged$runtimes
  mounts <- staged$mounts
  if (!length(runs) || is.null(mounts) || !nrow(mounts)) return(staged)
  limit <- cfg$limits$max_file_mib * 1024^2
  for (i in seq_along(runs)) {
    if (!isTRUE(runs[[i]]$backend %in% SPLIT_JAR_BACKENDS)) next
    jars <- as.character(unlist(runs[[i]]$options$jars))
    out <- character()
    for (j in jars) {
      rel <- sub("^files/", "", j)
      k <- match(rel, mounts$to)
      if (is.na(k) || file.size(mounts$from[k]) <= limit) {
        out <- c(out, j)
        next
      }
      parts <- split_jar(mounts$from[k], ss_work("jars", app$id), limit)
      dir <- dirname(rel)
      tos <- if (identical(dir, ".")) basename(parts) else file.path(dir, basename(parts))
      log_step(app$id, ": ", basename(rel), " (", sprintf("%.1f", file.size(mounts$from[k]) / 1024^2),
               " MiB) split into ", length(parts), " jars for the per-file limit")
      mounts <- rbind(mounts[-k, , drop = FALSE],
                      data.frame(from = parts, to = tos, size = file.size(parts), stringsAsFactors = FALSE))
      out <- c(out, if (identical(sub("^files/.*", "files/", j), "files/")) file.path("files", tos) else tos)
    }
    runs[[i]]$options$jars <- as.list(out)
  }
  staged$mounts <- mounts
  staged$runtimes <- runs
  staged
}

# ---- runtimes that must be up before the app's code runs -------------------
#
# reticulate's API is synchronous, and an app may call import("numpy") at the
# top of app.R. Pyodide can then answer synchronously (it runs in the webR
# worker), but only once it has booted, which is asynchronous: it needs the
# worker to be idle, so R cannot simply wait for it. CheerpJ is here too: its
# JVM starts with the page, and ghroute's .onLoad() already makes Java calls.
#
# So for these backends app.R starts with a check (boot_wrap_lines()): it
# sources _gallery_boot.R, which starts the runtimes and answers "pending",
# "ready" or "error: ...". While pending, app.R returns a stand-in app
# (_shinystatic_wait.R) instead of running the app's code. Its page reloads
# itself every few hundred milliseconds, which leaves the worker idle in
# between; once the runtimes are up it sources app.R again, now running the
# app's code, and hands every request to that app.
BOOT_BACKENDS <- c("pyodide", "cheerpj")
BOOT_FILE <- "_gallery_boot.R"
WAIT_FILE <- "_shinystatic_wait.R"

boot_file_lines <- function(id, runs) {
  boot <- Filter(function(r) isTRUE(r$backend %in% BOOT_BACKENDS), runs)
  if (!length(boot)) return(NULL)
  env <- runtime_prelude(id, runs)
  env <- env[startsWith(env, "Sys.setenv(")]
  calls <- vapply(boot, function(r) sprintf("    get(\".gallery_boot\", envir = asNamespace(%s))()",
                                            encodeString(r$package %||% r$name, quote = '"')), character(1))
  c(
    "# Added by shinystatic. app.R sources this first: it starts the runtimes the app",
    "# needs and answers \"pending\", \"ready\" or \"error: ...\" (see BOOT_BACKENDS in the",
    "# shinystatic package). It is not part of the app.",
    env,
    "local({",
    "  states <- c(",
    paste(calls, collapse = ",\n"),
    "  )",
    "  bad <- states[startsWith(states, \"error\")]",
    "  if (length(bad)) message(\"shinystatic: runtime boot: \", bad[1])",
    "  if (length(bad)) bad[1] else if (any(states == \"pending\")) \"pending\" else \"ready\"",
    "})"
  )
}

# app.R for an app with boot runtimes: the app's own code runs only once the
# runtimes are up. Wrapping it in `else { }` keeps its top level: braces do not
# make a new environment, and the value of the last expression (the app) is
# still what the file returns.
boot_wrap_lines <- function(body) {
  c(
    "# ---- shinystatic: the runtimes first, then the app -----------------------------",
    "# Until the runtimes are up, this file returns a stand-in app that sources it",
    "# again once they are (_shinystatic_wait.R).",
    sprintf(paste0("if (!isTRUE(getOption(\"shinystatic.started\")) && ",
                   "identical(source(%s, local = new.env())$value, \"pending\")) source(%s, local = new.env())$value else {"),
            encodeString(BOOT_FILE, quote = '"'), encodeString(WAIT_FILE, quote = '"')),
    paste0("# ", strrep("-", 77)),
    body,
    "}"
  )
}

# The stand-in app. Its page says the app is starting and reloads itself; each
# request asks _gallery_boot.R again, and once that answers anything but
# "pending" (or after five minutes), app.R is sourced again through
# shiny::shinyAppFile(), with the option shinystatic.started set so it runs the
# app's code, and every request goes to the app it returns.
wait_file_lines <- function() {
  r"---(# Added by shinystatic: the stand-in app while the runtimes start (see app.R).
local({
  dir <- getwd()
  t0 <- Sys.time()
  app <- NULL
  state <- function() {
    if (difftime(Sys.time(), t0, units = "secs") > 300) {
      message("shinystatic: the runtimes did not start in 5 minutes; starting the app anyway")
      return("timeout")
    }
    source(file.path(dir, "_gallery_boot.R"), local = new.env())$value
  }
  real <- function() {
    if (is.null(app)) {
      # app.R then runs the app's code, whatever the runtimes' state.
      options(shinystatic.started = TRUE)
      app <<- shiny::shinyAppFile(file.path(dir, "app.R"))
      if (is.function(app$onStart)) app$onStart()
    }
    app
  }
  page <- paste0(
    "<!doctype html><html lang='en'><meta charset='utf-8'><title>Starting</title>",
    "<body style='font-family: system-ui, sans-serif; color: #555; padding: 2rem'>",
    "<p>Starting the app's runtimes&hellip;</p>",
    "<script>setTimeout(function () { location.reload(); }, 300);</script></body></html>")
  structure(class = "shiny.appobj", list(
    httpHandler = function(req) {
      if (is.null(app) && identical(state(), "pending")) {
        if (identical(req$PATH_INFO, "/")) return(shiny::httpResponse(200L, "text/html; charset=UTF-8", page))
        return(shiny::httpResponse(503L, "text/plain; charset=UTF-8", "The app is starting."))
      }
      real()$httpHandler(req)
    },
    serverFuncSource = function() real()$serverFuncSource(),
    staticPaths = list(),
    onStart = NULL,
    onStop = function() if (!is.null(app) && is.function(app$onStop)) app$onStop(),
    options = list()
  ))
})
)---"
}

# ---- Pyodide, self-hosted ---------------------------------------------------
#
# The shinylive assets carry a full Pyodide distribution (for Shiny for Python;
# 0.27.7 with assets 0.10.12, 314.0.7 with assets 0.11.0, ~660 MB with every wheel). An app gets the core
# (~14 MB) plus the wheels it lists under `runtimes: reticulate: options:
# packages:` and their dependencies, copied once into apps/shinylive/pyodide/,
# where every app's worker finds it (../pyodide/ from apps/shinylive/webr/).
#
# Two layouts are supported. Up to Pyodide 0.27 (assets 0.10.*), the module
# Emscripten builds is a classic script, pyodide.asm.js. From Pyodide 314
# (assets 0.11.*; Pyodide's versions follow CPython's from 0.28 on) it is an ES
# module, pyodide.asm.mjs, loaded by pyodide.mjs; runtime.js picks the loader by
# which of the two it finds.
PYODIDE_CORE <- c("pyodide.js", "pyodide.asm.js", "pyodide.asm.wasm", "python_stdlib.zip", "pyodide-lock.json")
PYODIDE_CORE_MODULE <- c("pyodide.js", "pyodide.mjs", "pyodide.asm.mjs", "pyodide.asm.wasm", "python_stdlib.zip", "pyodide-lock.json")

# The core files of the distribution in `dir`.
pyodide_core_files <- function(dir) {
  if (file.exists(file.path(dir, "pyodide.asm.mjs"))) PYODIDE_CORE_MODULE else PYODIDE_CORE
}

# Pyodide's version. The lock file names it up to 0.27 (info: version:); from
# 314 it does not, and the loader carries it, as the string it reports as
# pyodide.version.
pyodide_version <- function(dir, lock = NULL) {
  v <- lock$info$version
  if (!is.null(v)) return(v)
  js <- file.path(dir, "pyodide.js")
  if (file.exists(js)) {
    text <- paste(readLines(js, warn = FALSE), collapse = "\n")
    m <- regmatches(text, regexec('getInstantiateWasmFunc"\\);var [A-Za-z_$][A-Za-z0-9_$]*="([0-9][^"]*)"', text))[[1]]
    if (length(m) == 2) return(m[2])
  }
  if (!is.null(lock$info$python)) paste0("for Python ", lock$info$python) else "unknown version"
}

pyodide_dist_dir <- function(cfg = read_config()) {
  file.path(shinylive_assets_dir(cfg), "shinylive", "pyodide")
}

# The packages to ship: what was asked for and everything it depends on, by the
# lock file. Unknown names are returned in $unknown.
pyodide_closure <- function(packages, lock) {
  pk <- lock$packages
  norm <- function(x) gsub("[-_.]+", "-", tolower(x))
  keys <- names(pk)
  by_norm <- stats::setNames(keys, norm(keys))
  want <- unique(norm(unlist(packages)))
  unknown <- want[!want %in% names(by_norm)]
  todo <- by_norm[intersect(want, names(by_norm))]
  seen <- character()
  while (length(todo)) {
    k <- todo[1]
    todo <- todo[-1]
    if (k %in% seen) next
    seen <- c(seen, k)
    deps <- norm(unlist(pk[[k]]$depends))
    todo <- c(todo, by_norm[deps[deps %in% names(by_norm)]])
  }
  list(packages = unname(seen),
       files = unname(vapply(seen, function(k) pk[[k]]$file_name, character(1))),
       unknown = unknown)
}

# Python modules an app imports: import("x") and py_require("x") in its R code,
# `import x` and `from x import y` in its .py files. Only the top-level name.
python_imports <- function(dir) {
  r <- list.files(dir, pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
  py <- list.files(dir, pattern = "\\.py$", recursive = TRUE, full.names = TRUE)
  grab <- function(lines, re) unlist(regmatches(lines, gregexpr(re, lines, perl = TRUE)))
  rl <- unlist(lapply(r, readLines, warn = FALSE))
  pl <- unlist(lapply(py, readLines, warn = FALSE))
  hits <- c(
    sub(".*[\"']([^\"']+)[\"'].*", "\\1", grab(rl, "\\b(import|py_require)\\(\\s*[\"'][A-Za-z_][A-Za-z0-9_.-]*[\"']")),
    sub("^\\s*import\\s+", "", grab(pl, "^\\s*import\\s+[A-Za-z_][A-Za-z0-9_.]*")),
    sub("^\\s*from\\s+", "", grab(pl, "^\\s*from\\s+[A-Za-z_][A-Za-z0-9_.]*(?=\\s+import)"))
  )
  unique(sub("\\..*$", "", hits))
}

# The Pyodide packages that provide those modules (by package name or by the
# import names in pyodide-lock.json); the standard library and unknown names drop out.
pyodide_packages_for <- function(modules, lock) {
  norm <- function(x) gsub("[-_.]+", "-", tolower(x))
  out <- character()
  for (k in names(lock$packages)) {
    names_k <- c(k, unlist(lock$packages[[k]]$imports))
    if (any(norm(names_k) %in% norm(modules))) out <- c(out, k)
  }
  out
}

# A pyodide runtime with no `packages:` gets the ones the app's code imports.
with_python_packages <- function(runs, stage, cfg = read_config()) {
  for (i in seq_along(runs)) {
    r <- runs[[i]]
    if (!identical(r$backend, "pyodide") || !is.null(r$options$packages) || !is.null(r$options$indexURL)) next
    lock_file <- file.path(pyodide_dist_dir(cfg), "pyodide-lock.json")
    if (!file.exists(lock_file)) next
    pk <- pyodide_packages_for(python_imports(stage), jsonlite::read_json(lock_file))
    if (length(pk)) {
      runs[[i]]$options$packages <- as.list(pk)
      log_step("Python packages found in the code: ", paste(pk, collapse = ", "))
    }
  }
  runs
}

stage_pyodide <- function(export_dir, packages, cfg = read_config()) {
  src <- pyodide_dist_dir(cfg)
  if (!file.exists(file.path(src, "pyodide-lock.json"))) {
    stop("Pyodide is not in the shinylive assets (", src, "); cannot ship the pyodide runtime")
  }
  lock <- jsonlite::read_json(file.path(src, "pyodide-lock.json"))
  version <- pyodide_version(src, lock)
  core <- pyodide_core_files(src)
  cl <- pyodide_closure(packages, lock)
  if (length(cl$unknown)) {
    stop("Not Pyodide packages (", version, "): ", paste(cl$unknown, collapse = ", "))
  }
  to <- file.path(export_dir, "shinylive", "pyodide")
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  for (f in c(core, cl$files)) {
    target <- file.path(to, f)
    if (file.exists(target) && file.size(target) == file.size(file.path(src, f))) next
    file.copy(file.path(src, f), target, overwrite = TRUE)
  }
  invisible(list(version = version, packages = cl$packages, files = c(core, cl$files)))
}

# ---- credits ----------------------------------------------------------------
#
# What an app page must say about the runtime it uses. CheerpJ's Community
# licence requires a visible "Built with CheerpJ" notice; the others are
# courtesy. Shown on the app's page in the gallery (gallery.json `credits`).
RUNTIME_CREDITS <- list(
  cheerpj = list(text = "Built with CheerpJ", url = "https://cheerpj.com/"),
  pyodide = list(text = "Python by Pyodide", url = "https://pyodide.org/")
)

# A standalone export has no gallery page around the app, so the notice goes
# on the app's own page: a small link in the bottom corner.
add_credit_notice <- function(app_dir, runs) {
  credits <- runtime_credits(runs)
  f <- file.path(app_dir, "index.html")
  if (!length(credits) || !file.exists(f)) return(invisible(FALSE))
  html <- readLines(f, warn = FALSE)
  if (any(grepl("shinystatic-credit", html, fixed = TRUE))) return(invisible(FALSE))
  links <- vapply(credits, function(c) sprintf('<a href="%s" target="_blank" rel="noopener">%s</a>',
                                               htmltools::htmlEscape(c$url), htmltools::htmlEscape(c$text)), "")
  tag <- paste0('<div class="shinystatic-credit" style="position:fixed;right:6px;bottom:4px;z-index:9999;',
                'font:11px system-ui,sans-serif;opacity:.75;background:rgba(255,255,255,.8);padding:1px 6px;border-radius:3px">',
                paste(links, collapse = " \u00b7 "), "</div>")
  writeLines(sub("</body>", paste0(tag, "\n</body>"), html, fixed = TRUE), f)
  invisible(TRUE)
}

runtime_credits <- function(runs) {
  backends <- unique(vapply(runs %||% list(), function(r) r$backend %||% "", character(1)))
  unname(RUNTIME_CREDITS[intersect(backends, names(RUNTIME_CREDITS))])
}
