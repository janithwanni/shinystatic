# The WebAssembly package index (repo.r-wasm.org) and the packages built into
# the shinylive webR image. Used for tier 1 of the assessment: does every package
# an app needs, and everything those packages need, exist as a WASM binary?

wasm_contrib_url <- function(repo, r_minor) {
  sprintf("%s/bin/emscripten/contrib/%s", sub("/$", "", repo), r_minor)
}

# Cached for a day in .gallery/cache, so repeated assessments are fast and offline-tolerant.
wasm_index <- function(cfg = read_config(), repo = cfg$wasm_repo, max_age_hours = 24, fields = NULL) {
  cache <- ss_work("cache", sprintf("PACKAGES-%s-%s.rds", gsub("[^a-z0-9]+", "_", tolower(repo)), cfg$r_minor))
  dir.create(dirname(cache), recursive = TRUE, showWarnings = FALSE)
  fresh <- file.exists(cache) && difftime(Sys.time(), file.mtime(cache), units = "hours") < max_age_hours
  if (!fresh) {
    url <- wasm_contrib_url(repo, cfg$r_minor)
    db <- tryCatch(
      utils::available.packages(contriburl = url, filters = list(), fields = fields),
      error = function(e) NULL, warning = function(w) NULL
    )
    if (is.null(db) || nrow(db) == 0) {
      if (file.exists(cache)) {
        log_warn("Could not refresh the WASM index from ", url, "; using the cached copy")
        return(readRDS(cache))
      }
      ss_abort(paste0("Could not download webR's package list from ", url, "."),
               c("The build needs the internet once (the list is then cached for a day): check the connection or proxy settings.",
                 paste0(cmd_hint("doctor"), " checks what the build can reach.")))
    }
    saveRDS(db, cache)
    return(db)
  }
  readRDS(cache)
}

# Packages that are part of the shinylive webR image itself (shiny, bslib, renv, ...)
# plus base R. They never need a download.
webr_builtin_packages <- function(cfg = read_config()) {
  assets <- shinylive_assets_dir(cfg)
  meta <- file.path(assets, "shinylive", "webr", "library.js.metadata")
  pkgs <- character()
  if (file.exists(meta)) {
    files <- jsonlite::read_json(meta)$files
    names <- vapply(files, function(f) f$filename, character(1))
    pkgs <- unique(sub("^/([^/]+)/.*$", "\\1", names[grepl("^/[^/]+/DESCRIPTION$", names)]))
  }
  vfs_lib <- file.path(assets, "shinylive", "webr", "vfs", "usr", "lib", "R", "library")
  if (dir.exists(vfs_lib)) pkgs <- c(pkgs, list.dirs(vfs_lib, full.names = FALSE, recursive = FALSE))
  unique(c(pkgs, base_packages()))
}

shinylive_assets_version <- function(cfg = read_config()) {
  cfg$assets_version %||% shinylive::assets_version()
}

shinylive_assets_dir <- function(cfg = read_config()) {
  # assets_ensure() downloads the assets if needed and returns their folder.
  as.character(shinylive::assets_ensure(version = shinylive_assets_version(cfg)))
}

# Runtime dependencies of one package from an index (Depends + Imports; LinkingTo is
# compile-time only and is not needed in the browser).
index_deps <- function(db, pkg) {
  if (!pkg %in% rownames(db)) return(character())
  fields <- db[pkg, intersect(c("Depends", "Imports"), colnames(db))]
  fields <- fields[!is.na(fields)]
  if (!length(fields)) return(character())
  deps <- unlist(strsplit(paste(fields, collapse = ","), ","))
  deps <- trimws(sub("\\(.*$", "", deps))
  deps <- deps[nzchar(deps) & deps != "R"]
  unique(deps)
}

# Breadth-first closure from the app's top-level packages. Returns, for every
# package reached, whether it is available and which top-level package pulled it in.
#
# `local` lists pure-R packages that have no WebAssembly build but are installed
# in the project library; they are shipped as-is (see local_build_info()).
resolve_closure <- function(top, db, builtin, local = list()) {
  seen <- list()
  queue <- lapply(unique(top), function(p) list(pkg = p, via = p, chain = p))
  while (length(queue)) {
    item <- queue[[1]]; queue <- queue[-1]
    p <- item$pkg
    if (!is.null(seen[[p]])) next
    is_builtin <- p %in% builtin
    in_index <- p %in% rownames(db)
    is_local <- !is_builtin && !in_index && !is.null(local[[p]])
    seen[[p]] <- list(
      package = p,
      top_level = item$via,
      chain = item$chain,
      source = if (is_builtin) "builtin" else if (in_index) "wasm-repo" else if (is_local) "local-build" else "missing",
      wasm_version = if (in_index) unname(db[p, "Version"]) else if (is_local) local[[p]]$version else NA_character_
    )
    if (!is_builtin && (in_index || is_local)) {
      deps <- if (in_index) index_deps(db, p) else local[[p]]$deps
      for (d in deps) {
        if (is.null(seen[[d]])) queue[[length(queue) + 1]] <- list(pkg = d, via = item$via, chain = c(item$chain, d))
      }
    }
  }
  seen
}

# A package with no WebAssembly build can still be shipped:
#   pure R      if installed in the project library for the same R minor version as
#               webR: a binary package is just the installed folder, and R's
#               lazy-load files are platform independent. Verified 2026-12-05 with a
#               golem-style package in shinylive 0.10.12 / webR 0.6.0.
#   compiled    if R-universe has a WebAssembly build of the installed version
#               (universe.R), or else once it has been built from its source
#               with rwasm in Docker (wasm_build.R). An export (option
#               shinystatic.wasm_build) downloads or builds it.
# Returns list(ok, kind = "pure-r" | "wasm-build", version, deps, path, tgz), or
# list(ok = FALSE, why = ...) when the package cannot be shipped.
local_build_info <- function(pkg, cfg = read_config()) {
  # rJava, reticulate, V8: their own builds cannot run in the page; a shim does.
  if (pkg %in% names(SHIM_BACKENDS)) return(list(ok = FALSE, why = sprintf("the %s shim stands in for it (`runtimes: %s:`)", pkg, pkg)))
  path <- system.file(package = pkg, lib.loc = project_lib())
  if (!nzchar(path)) return(list(ok = FALSE, why = "not installed in the project library"))
  desc <- read.dcf(file.path(path, "DESCRIPTION"))
  if (dir.exists(file.path(path, "libs"))) {
    u <- universe_build(pkg, cfg)
    if (u$ok) {
      return(list(ok = TRUE, kind = "wasm-build", source = "r-universe", repo = u$repo, version = u$version,
                  deps = desc_deps(desc), path = path, tgz = u$tgz))
    }
    w <- if (isTRUE(getOption("shinystatic.wasm_build"))) wasm_build_package(pkg, cfg) else wasm_build_lookup(pkg, cfg)
    if (!w$ok) {
      return(list(ok = FALSE, why = if (isTRUE(w$can_build))
        sprintf("it has compiled code, and %s; an export builds it for WebAssembly with rwasm in Docker", u$why)
        else paste0(w$why, " (and ", u$why, ")")))
    }
    return(list(ok = TRUE, kind = "wasm-build", version = w$version, deps = desc_deps(desc), path = path, tgz = w$tgz,
                universe_why = u$why))
  }
  built <- if ("Built" %in% colnames(desc)) unname(desc[1, "Built"]) else ""
  built_minor <- sub("^R ([0-9]+\\.[0-9]+).*$", "\\1", built)
  fit <- r_version_fit(built_minor, cfg$r_minor)
  if (!fit$ok) return(list(ok = FALSE, why = fit$why))
  list(ok = TRUE, kind = "pure-r", version = unname(desc[1, "Version"]), deps = desc_deps(desc), path = path,
       built_r = built_minor, note = fit$note, newer = fit$newer)
}

# Whether a pure-R package installed under R `built` (major.minor) loads in
# webR's R `webr`. Its installed form (lazy-load database, serialized S4 and R6
# metadata, byte code) carries across R 4.x: a package installed under R 4.1,
# 4.3, 4.5 and 4.6.2 loaded and ran in webR's R 4.6 (dev/rversions/ in the
# source repository). R refuses packages built before R 4.0. One built under a
# newer R loads too, with a warning, but may call functions webR's R lacks.
r_version_fit <- function(built, webr) {
  if (!grepl("^[0-9]+\\.[0-9]+$", built)) return(list(ok = FALSE, why = "its DESCRIPTION has no Built: field (it was not installed by R)"))
  b <- as.integer(strsplit(built, ".", fixed = TRUE)[[1]])
  w <- as.integer(strsplit(webr, ".", fixed = TRUE)[[1]])
  if (b[1] != w[1]) return(list(ok = FALSE, why = sprintf("it was installed for R %s, and webR runs R %s (a different major version)", built, webr)))
  if (b[2] == w[2]) return(list(ok = TRUE))
  newer <- b[2] > w[2]
  list(ok = TRUE, newer = newer, note = sprintf("installed under R %s; webR runs R %s", built, webr))
}

# Depends + Imports of a read.dcf() DESCRIPTION, without versions or R itself.
desc_deps <- function(desc) {
  fields <- intersect(c("Depends", "Imports"), colnames(desc))
  deps <- if (length(fields)) unlist(strsplit(paste(stats::na.omit(desc[1, fields]), collapse = ","), ",")) else character()
  deps <- trimws(sub("\\(.*$", "", deps))
  setdiff(deps[nzchar(deps)], "R")
}
