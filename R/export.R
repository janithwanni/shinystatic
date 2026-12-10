# Export: shinylive::export() every runnable app into one shared site, then
# post-process that site.
#
# Post-processing:
#   1. metadata.rds gets each package's runtime dependencies (`deps`).
#   2. shinylive.js is patched so an app mounts only the packages it needs.
#      Without this, shinylive mounts every package listed for the site, so in a
#      gallery each app downloads the packages of every other app (measured: the
#      plain faithful app pulled 50 MB of plotly/DT/ggplot2 belonging to another app).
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
#    each bundled .tgz, so the patched loader can work out an app's closure.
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
# differ from the assets, so the patched ones are put back before a build and
# patched again after it.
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

# 2. Patch shinylive.js. Each anchor must match exactly once, so a new shinylive
#    version that changes this code fails loudly instead of silently losing a fix.
#    Each patch has its own marker, so re-running only applies what is missing.
PATCH_MARKER <- "# shiny-gallery patch: mount only this app's packages"
QUERY_MARKER <- "/* shiny-gallery patch: pass the page's query string to the app */"
BOOT_MARKER <- "/* shiny-gallery patch v3: wait for runtimes that boot before the app */"
# Markers of earlier versions of a patch: finding one means the file carries an
# old patch, so it is restored from the assets and patched afresh.
OLD_MARKERS <- c("/* shiny-gallery patch: wait for runtimes that boot before the app */",
                 "/* shiny-gallery patch v2: wait for runtimes that boot before the app */")

# The R code embedded in shinylive.js (inside a template literal): mount only the
# packages this app needs.
mount_patch <- function() {
  filter_code <- paste(
    "",
    paste0("    ", PATCH_MARKER),
    "    if (!is.null(appDir) && length(metadata) > 0 &&",
    "        all(vapply(metadata, function(d) !is.null(d$deps), logical(1)))) {",
    "      need <- unique(renv::dependencies(appDir, quiet = TRUE)$Package)",
    "      repeat {",
    "        more <- unique(unlist(lapply(metadata[intersect(need, names(metadata))], function(d) d$deps)))",
    "        new <- setdiff(more, need)",
    "        if (length(new) == 0) break",
    "        need <- c(need, new)",
    "      }",
    "      metadata <- metadata[intersect(names(metadata), need)]",
    "    }",
    sep = "\n"
  )
  # The R code lives inside a JavaScript template literal; make sure nothing we
  # added could end or interpolate it.
  if (grepl("`|\\$\\{", filter_code)) stop("Patch code must not contain backticks or ${")
  list(marker = PATCH_MARKER, edits = list(
    c(".mount_vfs_images <- function() {", ".mount_vfs_images <- function(appDir = NULL) {"),
    c("    metadata <- readRDS(metadata_path)\n", paste0("    metadata <- readRDS(metadata_path)", filter_code, "\n")),
    c("  .mount_vfs_images()\n", "  .mount_vfs_images(appDir)\n")
  ))
}

# shinylive loads the R app in an inner iframe at a service-worker URL without the
# page's query string, so session$clientData$url_search is always "". Give the inner
# frame the page's query string, minus shinylive's own parameters. The anchor is the
# R viewer (it follows .shiny_tick()); the Python viewer is left alone.
query_patch <- function() {
  anchor <- paste0(
    "          webRProxy.runRAsync(\".shiny_tick()\");\n",
    "        }, 100);\n",
    "        viewerFrameRef.current.src = appInfo.urlPath;"
  )
  replacement <- paste0(
    "          webRProxy.runRAsync(\".shiny_tick()\");\n",
    "        }, 100);\n",
    "        ", QUERY_MARKER, "\n",
    "        viewerFrameRef.current.src = appInfo.urlPath + (() => {\n",
    "          const q = new URLSearchParams(window.location.search);\n",
    "          for (const k of [\"_shinylive-mode\", \"webworker\"]) q.delete(k);\n",
    "          const s = q.toString();\n",
    "          return s ? \"?\" + s : \"\";\n",
    "        })();"
  )
  list(marker = QUERY_MARKER, edits = list(c(anchor, replacement)))
}

# An app whose runtime must be up before app.R runs (Pyodide for reticulate)
# carries _gallery_boot.R (boot_file_lines() in shims.R). .start_app() sources
# app.R (it builds the app object), so the wait goes before it: mount the app's
# packages (as .start_app() would; it skips what is mounted), then source the
# boot file until it answers "ready". Each evalRString() hands control back to
# the worker's event loop, which is what lets the boot's downloads and compiles
# progress. Apps without the file answer "ready" at once.
boot_patch <- function() {
  anchor <- "          await webRProxy.runRAsync(\".start_app(appName, appDir, devMode)\", {"
  wait <- r"---(
          {
            // The page's JVM (runtimes/cheerpj/jvm-host.js): R calls it at this URL.
            if (window.__shinystaticJvm) {
              await webRProxy.webR.evalRString("Sys.setenv(SHINYSTATIC_JVM = " + JSON.stringify(window.__shinystaticJvm.url) + "); 'ok'");
            }
            // The page's JavaScript contexts (runtimes/js/js-host.js), for the V8 shim.
            if (window.__shinystaticJs) {
              await webRProxy.webR.evalRString("Sys.setenv(SHINYSTATIC_JS = " + JSON.stringify(window.__shinystaticJs.url) + "); 'ok'");
            }
            const boot = "{ f <- file.path(" + JSON.stringify(appDir) + ", \"_gallery_boot.R\"); " +
              "if (!file.exists(f)) \"ready\" else { " +
              "if (!isTRUE(get0(\".gallery_boot_mounted\", globalenv()))) { " +
              ".mount_vfs_images(" + JSON.stringify(appDir) + "); assign(\".gallery_boot_mounted\", TRUE, globalenv()) }; " +
              "as.character(source(f, local = new.env())$value)[1] } }";
            const t0 = Date.now();
            for (;;) {
              let s;
              try { s = await webRProxy.webR.evalRString(boot); } catch (e) { s = "error: " + ((e && e.message) || e); }
              if (s !== "pending") { if (s !== "ready") console.error("shinystatic: runtime boot: " + s); break; }
              if (Date.now() - t0 > 300000) { console.error("shinystatic: runtime boot timed out"); break; }
              await new Promise((r) => setTimeout(r, 100));
            }
          }
)---"
  list(marker = BOOT_MARKER, edits = list(c(anchor, paste0("          ", BOOT_MARKER, wait, anchor))))
}

patch_shinylive_js <- function(export_dir, cfg = read_config()) {
  js_file <- file.path(export_dir, "shinylive", "shinylive.js")
  js <- readChar(js_file, file.size(js_file), useBytes = TRUE)
  if (any(vapply(OLD_MARKERS, grepl, logical(1), x = js, fixed = TRUE))) {
    restore_shinylive_js(export_dir, cfg)
    js <- readChar(js_file, file.size(js_file), useBytes = TRUE)
  }
  done <- character()
  for (patch in list(mount_patch(), query_patch(), boot_patch())) {
    if (grepl(patch$marker, js, fixed = TRUE)) next
    for (e in patch$edits) {
      n <- lengths(regmatches(js, gregexpr(e[1], js, fixed = TRUE)))
      if (n != 1) {
        stop("Cannot patch shinylive.js: expected the anchor once, found it ", n, " times:\n  ", e[1],
             "\nThe shinylive assets version probably changed; update shinystatic/R/export.R.")
      }
      js <- sub(e[1], e[2], js, fixed = TRUE)
    }
    done <- c(done, patch$marker)
  }
  if (!length(done)) return(invisible("already patched"))
  writeChar(js, js_file, eos = NULL, useBytes = TRUE)
  invisible("patched")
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
