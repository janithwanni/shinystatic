# Export: shinylive::export() every runnable app into one shared site, then
# post-process that site.
#
# shinylive's own files are left as they are. The pages come from shinystatic's
# template (inst/site/template), whose start.js registers shinystatic's service
# worker (shinylive's, plus shinystatic's routes: inst/site/files) and then
# loads shinylive; see start.js for what that gives R.
#
# Post-processing:
#   1. metadata.rds gets each package's runtime dependencies (`deps`).
#   2. Each app gets its own package list, <app>/_shinystatic/metadata.rds, which
#      the service worker gives webR in place of the site's. Without it,
#      shinylive mounts every package listed for the site, so in a gallery each
#      app downloads the packages of every other app (measured: the plain
#      faithful app pulled 50 MB of plotly/DT/ggplot2 belonging to another app).
#   3. Size checks against the host's limits.

# shinylive::export() reads each package's installed DESCRIPTION, so the app's
# packages must be installed (in the project library).
install_app_packages <- function(assessment, builtin) {
  need <- setdiff(unlist(assessment$packages$top_level), builtin)
  have <- vapply(need, function(p) nzchar(system.file(package = p, lib.loc = project_lib())), logical(1))
  todo <- need[!have]
  if (length(todo)) {
    log_step("Installing ", paste(todo, collapse = ", "), " into the project library")
    # pak installs all or none; when one ref fails (not on CRAN), install the
    # rest one by one so that one alone is reported missing.
    ok <- tryCatch({ pak::pkg_install(todo, lib = project_lib(), ask = FALSE, upgrade = FALSE); TRUE },
                   error = function(e) FALSE)
    if (!ok) for (p in todo) tryCatch(pak::pkg_install(p, lib = project_lib(), ask = FALSE, upgrade = FALSE),
                                      error = function(e) log_warn("Could not install ", p, ": ", conditionMessage(e)))
  }
  invisible(todo[vapply(todo, function(p) nzchar(system.file(package = p, lib.loc = project_lib())), logical(1))])
}

export_app <- function(app, staged, cfg = read_config(), local_builds = character()) {
  warnings <- character()
  if (!is.character(staged)) staged <- split_runtime_jars(app, prepare_jvm(app, staged, local_builds, cfg), cfg)
  src <- export_source_dir(app, staged, cfg)
  # Only this app's own folder (index.html, app.json, edit/, files/); the shared
  # shinylive assets and package store are untouched.
  unlink(file.path(cfg$export_dir, app$id), recursive = TRUE)
  # It finds those packages on .libPaths(), so the build library goes first.
  withCallingHandlers(
    withr::with_libpaths(project_lib(), action = "prefix", shinylive::export(
      src$dir, cfg$export_dir,
      subdir = app$id,
      assets_version = shinylive_assets_version(cfg),
      template_dir = site_template_dir(),
      template_params = list(SHINYSTATIC_APP = app$id),
      package_cache = TRUE,
      quiet = TRUE
    )),
    warning = function(w) {
      warnings <<- c(warnings, cli::ansi_strip(conditionMessage(w)))
      invokeRestart("muffleWarning")
    }
  )
  # "Can't find X in Wasm binary repository" means the app will fail at run time,
  # unless X is a pure-R package we ship ourselves (ship_local_packages()).
  missing <- grep("Can't find|larger than the maximum allowed", warnings, value = TRUE)
  for (p in local_builds) missing <- grep(sprintf("Can't find %s ", p), missing, value = TRUE, invert = TRUE, fixed = TRUE)
  copy_served_files(staged, src$served, file.path(cfg$export_dir, app$id), src$split)
  stage_runtimes(staged$runtimes, file.path(cfg$export_dir, app$id))
  for (r in jvm_runs(staged$runtimes)) {
    n <- finish_jvm_export(file.path(cfg$export_dir, app$id), r, src$served, src$split)
    log_step(app$id, ": JVM in the page, ", length(r$options$jars), " jar(s), ", n, " file(s) for Java")
  }
  if (any(vapply(staged$runtimes %||% list(), function(r) identical(r$backend, "js"), logical(1))))
    inject_host(file.path(cfg$export_dir, app$id), "runtimes/js/js-host.js")
  for (r in Filter(function(r) identical(r$backend, "pyodide") && is.null(r$options$indexURL), staged$runtimes %||% list())) {
    py <- stage_pyodide(cfg$export_dir, r$options$packages, cfg)
    log_step("Pyodide ", py$version, ": core", if (length(py$packages)) paste0(" + ", paste(py$packages, collapse = ", ")))
  }
  set_index_title(file.path(cfg$export_dir, app$id), app$title)
  list(warnings = warnings, blocking = missing, served = src$served)
}

set_index_title <- function(dir, title) {
  for (f in c(file.path(dir, "index.html"), file.path(dir, "edit", "index.html"))) {
    if (!file.exists(f)) next
    html <- readLines(f, warn = FALSE)
    html <- sub("<title>.*</title>", sprintf("<title>%s</title>", htmltools::htmlEscape(title)), html)
    writeLines(html, f)
  }
}

# Ship packages that have no WebAssembly build on the repos (see local_build_info()):
# a pure-R package is the installed folder, tarred; a compiled one is its rwasm
# build (wasm_build.R). Each is registered in metadata.rds the way shinylive
# registers downloaded binaries. shinylive's loader cannot mount these (no tar
# index) and falls back to extracting them, which is fine for small packages.
ship_local_packages <- function(export_dir, pkgs, cfg = read_config()) {
  pkg_root <- file.path(export_dir, "shinylive", "webr", "packages")
  meta_file <- file.path(pkg_root, "metadata.rds")
  meta <- if (file.exists(meta_file)) readRDS(meta_file) else list()
  for (p in unique(pkgs)) {
    # A shim is a source package in shims/, not something installed in the project
    # library; build_info() looks it up there before falling back to the library.
    info <- build_info(p, cfg)
    if (!isTRUE(info$ok)) stop("Cannot ship ", p, " as a local build: ", info$why)
    file <- sprintf("%s_%s.tgz", p, info$version)
    dir <- file.path(pkg_root, p)
    unlink(dir, recursive = TRUE)
    dir.create(dir, recursive = TRUE)
    if (identical(info$kind, "wasm-build")) {
      # Already checked and scrubbed when it was built.
      file.copy(info$tgz, file.path(dir, file))
    } else {
      # Pack a scrubbed copy, so local paths and the user name stay off the site
      # and the project library is left as pak installed it.
      tmp <- tempfile("ship-")
      dir.create(tmp)
      on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
      file.copy(packable_dir(info, tmp), tmp, recursive = TRUE)
      scrub_package_dir(file.path(tmp, p))
      if (drop_java_payload(file.path(tmp, p), pkgs, cfg)) {
        log_step(p, ": dropped its java/ folder (the rJava runtime serves the jars)")
      }
      tar_package_dir(tmp, p, file.path(dir, file))
    }
    meta[[p]] <- list(
      name = stats::setNames(p, p), version = info$version, cached = TRUE,
      assets = list(list(filename = file, url = NA_character_, version = info$version)),
      type = "package", ref = paste0("local-build::", p), path = sprintf("packages/%s/%s", p, file)
    )
    log_ok("Shipped ", switch(info$kind, `wasm-build` = if (identical(info$source, "r-universe")) "R-universe's WebAssembly build" else "WebAssembly build",
                               shim = "shim (runtime-backed package)", "local build"),
           " of ", p, " ", info$version)
  }
  saveRDS(meta, meta_file)
  invisible(pkgs)
}

# A package that talks to Java through rJava carries its jars in java/ (ghroute:
# 42.8 MB, over the per-file limit once tarred). When rJava itself is the shim,
# nothing in the browser reads that folder: the runtime loads the jars the app
# declares under `runtimes: rJava: jars:`. So the copy that ships drops it.
# Returns TRUE when it removed something.
drop_java_payload <- function(pkg_dir, pkgs, cfg = read_config()) {
  if (!"rJava" %in% pkgs || !dir.exists(file.path(pkg_dir, "java"))) return(FALSE)
  if (!identical(build_info("rJava", cfg)$kind, "shim")) return(FALSE)
  d <- read.dcf(file.path(pkg_dir, "DESCRIPTION"), fields = c("Depends", "Imports"))
  deps <- trimws(sub("\\(.*$", "", unlist(strsplit(paste(d[!is.na(d)], collapse = ","), ","))))
  if (!"rJava" %in% deps) return(FALSE)
  unlink(file.path(pkg_dir, "java"), recursive = TRUE)
  TRUE
}

# The folder to pack. A shim lives in shims/ as source, and `library()` in webR
# needs an installed package, so it is installed into a scratch library first
# (the same layout a local build already has in the project library).
packable_dir <- function(info, tmp) {
  if (!identical(info$kind, "shim")) return(info$path)
  lib <- file.path(tmp, "lib")
  dir.create(lib, recursive = TRUE)
  utils::install.packages(info$path, lib = lib, repos = NULL, type = "source", quiet = TRUE)
  installed <- file.path(lib, info$package)
  if (!file.exists(file.path(installed, "DESCRIPTION"))) {
    stop("Cannot ship the ", info$package, " shim: installing ", info$path, " failed")
  }
  installed
}

# 1. Add `deps` to every package in metadata.rds, read from the DESCRIPTION inside
#    each bundled .tgz, so app_metadata() can work out an app's closure.
augment_metadata <- function(export_dir) {
  pkg_root <- file.path(export_dir, "shinylive", "webr", "packages")
  meta_file <- file.path(pkg_root, "metadata.rds")
  if (!file.exists(meta_file)) return(invisible(list()))
  meta <- readRDS(meta_file)
  for (name in names(meta)) {
    entry <- meta[[name]]
    deps <- character()
    if (!is.null(entry$path) && grepl("\\.tgz$", entry$path)) {
      tgz <- file.path(export_dir, "shinylive", "webr", entry$path)
      tmp <- tempfile()
      ok <- tryCatch({
        utils::untar(tgz, files = file.path(name, "DESCRIPTION"), exdir = tmp, tar = "internal")
        TRUE
      }, error = function(e) FALSE, warning = function(w) FALSE)
      desc_file <- file.path(tmp, name, "DESCRIPTION")
      if (ok && file.exists(desc_file)) {
        d <- read.dcf(desc_file, fields = c("Depends", "Imports"))
        d <- d[!is.na(d)]
        if (length(d)) {
          deps <- trimws(sub("\\(.*$", "", unlist(strsplit(paste(d, collapse = ","), ","))))
          deps <- setdiff(deps[nzchar(deps)], "R")
        }
      }
      unlink(tmp, recursive = TRUE)
    }
    # character(0) is stored as an empty vector, not NULL, so the loader knows it was set.
    meta[[name]]$deps <- deps
  }
  saveRDS(meta, meta_file)
  invisible(meta)
}

# shinylive::export() refuses to export into a site whose copies of its files
# differ from the assets. shinystatic leaves them alone, but sites built by
# earlier versions carry patched copies: put the originals back.
restore_shinylive_js <- function(export_dir, cfg = read_config()) {
  pairs <- list(c("shinylive", "shinylive.js"), c("shinylive-sw.js"))
  done <- FALSE
  for (p in pairs) {
    target <- do.call(file.path, as.list(c(export_dir, p)))
    if (!file.exists(target)) next
    file.copy(do.call(file.path, as.list(c(shinylive_assets_dir(cfg), p))), target, overwrite = TRUE)
    done <- TRUE
  }
  invisible(done)
}

site_template_dir <- function() ss_resource("site", "template")

# shinystatic's service worker and page script, at the top of the site, and the
# runtime bridge next to them (runtimes/sw-runtime.js).
install_site_files <- function(export_dir) {
  from <- ss_resource("site", "files")
  files <- list.files(from, recursive = TRUE, all.files = TRUE)
  for (f in files) {
    dir.create(dirname(file.path(export_dir, f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(from, f), file.path(export_dir, f), overwrite = TRUE)
  }
  file.copy(file.path(runtimes_dir(), "sw-runtime.js"), file.path(export_dir, "shinystatic", "sw-runtime.js"), overwrite = TRUE)
  invisible(c(files, "shinystatic/sw-runtime.js"))
}

# The packages an app needs: what its R code uses (as shinylive finds it at run
# time, with renv::dependencies()), and their dependencies by metadata.rds.
app_needs <- function(files, meta) {
  tmp <- tempfile("app-")
  on.exit(unlink(tmp, recursive = TRUE))
  for (f in files) {
    if (!identical(f$type, "text") || !grepl("(\\.(R|r|Rmd|rmd|qmd)|^DESCRIPTION)$", basename(f$name))) next
    path <- file.path(tmp, f$name)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(f$content, path, useBytes = TRUE)
  }
  need <- if (dir.exists(tmp)) unique(renv::dependencies(tmp, quiet = TRUE)$Package) else character()
  repeat {
    more <- unique(unlist(lapply(meta[intersect(need, names(meta))], function(d) d$deps)))
    new <- setdiff(more, need)
    if (!length(new)) break
    need <- c(need, new)
  }
  need
}

# 2. Each app's own package list, from the site's metadata.rds. Rewritten for
#    every app at the end of a build, since apps share the package store.
write_app_metadata <- function(export_dir) {
  meta_file <- file.path(export_dir, "shinylive", "webr", "packages", "metadata.rds")
  if (!file.exists(meta_file)) return(invisible(0L))
  meta <- readRDS(meta_file)
  if (!all(vapply(meta, function(d) !is.null(d$deps), logical(1)))) return(invisible(0L))
  apps <- list.files(export_dir, pattern = "^app\\.json$", recursive = TRUE, full.names = TRUE)
  apps <- apps[!startsWith(fwd_slashes(apps), fwd_slashes(file.path(export_dir, "shinylive")))]
  for (f in apps) {
    files <- jsonlite::fromJSON(f, simplifyVector = FALSE)
    need <- app_needs(files, meta)
    out <- file.path(dirname(f), "_shinystatic", "metadata.rds")
    dir.create(dirname(out), showWarnings = FALSE)
    saveRDS(meta[intersect(names(meta), need)], out)
  }
  invisible(length(apps))
}

# 3. Host limits. Returns a list of problems (empty if fine).
check_site_limits <- function(export_dir, cfg = read_config()) {
  files <- list.files(export_dir, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  sizes <- file.size(files)
  limit <- cfg$limits$max_file_mib * 1024^2
  problems <- list()
  over <- files[sizes > limit]
  for (f in over) {
    problems[[length(problems) + 1]] <- sprintf("%s is %.1f MiB (limit %d MiB)",
      sub(paste0(export_dir, "/"), "", f, fixed = TRUE), file.size(f) / 1024^2, cfg$limits$max_file_mib)
  }
  if (length(files) > cfg$limits$max_files) {
    problems[[length(problems) + 1]] <- sprintf("%d files (limit %d)", length(files), cfg$limits$max_files)
  }
  list(
    problems = problems,
    files = length(files),
    total_mib = round(sum(sizes) / 1024^2, 1),
    largest = list(file = sub(paste0(export_dir, "/"), "", files[which.max(sizes)], fixed = TRUE),
                   mib = round(max(sizes) / 1024^2, 1))
  )
}

# Bytes a first-time visitor downloads for one app: shared webR core plus the
# app's own package closure plus its app.json. Used for the size shown on each card.
estimate_download_mib <- function(export_dir, app_id, closure_pkgs) {
  webr <- file.path(export_dir, "shinylive", "webr")
  core <- c("R.wasm", "R.js", "webr-worker.js", "library.data.gz", "libRblas.so", "libRlapack.so")
  core_bytes <- sum(file.size(file.path(webr, core)), na.rm = TRUE)
  meta_file <- file.path(webr, "packages", "metadata.rds")
  pkg_bytes <- 0
  if (file.exists(meta_file)) {
    meta <- readRDS(meta_file)
    for (p in intersect(closure_pkgs, names(meta))) {
      if (!is.null(meta[[p]]$path)) pkg_bytes <- pkg_bytes + file.size(file.path(webr, meta[[p]]$path))
    }
  }
  app_json <- file.size(file.path(export_dir, app_id, "app.json"))
  round((core_bytes + pkg_bytes + sum(app_json, na.rm = TRUE)) / 1024^2, 1)
}
