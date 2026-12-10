# Building a site: apps exported into one folder, sharing shinylive's assets
# and its package store. export() builds a site for one or more app folders;
# the gallery in this repo builds its own from gallery.yml with the same two
# steps: build_app() for each app, then finish_site().

# What every app's assessment needs, loaded once per run.
site_context <- function(cfg = read_config()) {
  list(db = wasm_index(cfg), builtin = webr_builtin_packages(cfg), hazards = read_hazards())
}

# Stage, assess and (for cmd = "build") export one app. Returns its result: the
# assessment, plus what the export found. Never throws: a failure is a blocking
# problem in the result.
build_app <- function(app, cfg = read_config(), cmd = c("build", "assess", "stage"), ctx = site_context(cfg)) {
  cmd <- match.arg(cmd)
  tryCatch({
    staged <- stage_app(app, cfg)
    if (cmd == "stage") {
      log_ok("Staged in ", staged$stage)
      return(list(id = app$id, status = "staged", problems = list()))
    }
    a <- assess_app(app, staged, cfg, ctx$db, ctx$builtin, ctx$hazards)
    # A package with no WebAssembly build ships as the pure-R copy installed in the
    # project library, which is empty on a first build: install the app's packages
    # and look again. This comes first, because what they depend on (RJDBC > rJava)
    # decides which runtimes the app needs.
    if (any(startsWith(vapply(a$problems, `[[`, character(1), "id"), "missing:")) &&
        length(install_app_packages(a, ctx$builtin)))
      a <- assess_app(app, staged, cfg, ctx$db, ctx$builtin, ctx$hazards)
    # rJava, reticulate or V8 used without `runtimes:`: turn their shims on.
    extra <- implied_runtimes(a, names(app$runtimes))
    if (length(extra)) {
      for (n in extra) {
        app$runtimes[[n]] <- list()
        log_step(app$id, ": ", n, " runs on the ", SHIM_BACKENDS[[n]], " runtime (", n, " shim)")
      }
      staged$runtimes <- with_python_packages(resolve_runtimes(normalise_runtimes(app$runtimes)), staged$stage, cfg)
      a <- assess_app(app, staged, cfg, ctx$db, ctx$builtin, ctx$hazards)
    }
    a$source <- staged[setdiff(names(staged), c("stage", "copied", "autofix"))]
    cp <- staged$copied
    if (!is.null(cp)) a$files <- list(count = cp$files, from_git = isTRUE(cp$git),
                                      excluded = length(cp$excluded), secrets_skipped = as.list(cp$secrets_skipped))
    if (cmd != "build" || a$status == "blocked") return(a)
    install_app_packages(a, ctx$builtin)
    # Packages the app loads indirectly, found by running it natively (trace.R).
    # `trace: false` turns this off for an app.
    if (!isFALSE(app$trace)) {
      ah <- auto_hints(app, staged, a, cfg, ctx$db, ctx$builtin, ctx$hazards)
      a <- c(ah$assessment[setdiff(names(ah$assessment), c("source", "files"))], a[c("source", "files")])
      a$problems <- c(a$problems, traced_problems(ah$found))
      a$traced <- lapply(ah$found[c("hints", "no_wasm", "optional")], as.list)
      sev <- vapply(a$problems, `[[`, character(1), "severity")
      a$status <- if (any(sev == "block")) "blocked" else if (any(sev == "warn")) "runs-with-warnings" else "runs"
      if (a$status == "blocked") return(a)
    }
    gone <- strip_description_packages(staged$stage, a$description_unlisted)
    if (length(gone)) log_step(app$id, ": left out of the shipped DESCRIPTION (no code loads them, no WebAssembly build): ", paste(gone, collapse = ", "))
    ex <- export_app(app, staged, cfg, unlist(a$local_builds))
    a$export <- list(warnings = ex$warnings)
    for (b in ex$blocking) {
      a$problems[[length(a$problems) + 1]] <- list(severity = "block", id = "export:missing", reason = b)
    }
    if (length(ex$blocking)) {
      a$status <- "blocked"
      unlink(file.path(cfg$export_dir, app$id), recursive = TRUE)
    }
    a$closure_packages <- vapply(a$packages$closure, function(x) x$package, character(1))
    a
  }, error = function(e) {
    # Logged once, with the other problems (log_problems()). A shinystatic_error
    # carries its own fix; its message has the fix appended, which is dropped here.
    msg <- if (inherits(e, "shinystatic_error")) sub("\n.*$", "", conditionMessage(e)) else conditionMessage(e)
    list(id = app$id, status = "blocked", problems = list(list(
      severity = "block", id = "build:error", reason = "The build failed", detail = msg, fix = e$fix)))
  })
}

log_problems <- function(res, severities = c("block", "warn", "info")) {
  for (p in res$problems %||% list()) {
    if (!p$severity %in% severities) next
    f <- switch(p$severity, block = log_err, warn = log_warn, log_step)
    reason <- p$reason %||% p$id
    if (length(p$detail)) reason <- sub("[.]$", "", reason)
    f(reason, if (length(p$detail)) paste0(": ", paste(unlist(p$detail), collapse = "; ")))
    # Only for what needs doing: a note (info) is information, not a task.
    if (p$severity != "info") for (x in unlist(p$fix)) log_fix(x)
  }
}

log_result <- function(res) {
  sev <- vapply(res$problems %||% list(), function(p) p$severity, character(1))
  msg <- sprintf("%s: %s (%d blocking, %d warnings)", res$id, res$status, sum(sev == "block"), sum(sev == "warn"))
  if (res$status == "blocked") log_err(msg) else if (sum(sev == "warn")) log_warn(msg) else log_ok(msg)
  invisible(res)
}

# After the apps: the shared package store, each app's package list,
# shinystatic's service worker, and the host's limits. `local_builds` must cover every app in the
# folder, not only the ones built this time (they share one package store).
finish_site <- function(export_dir, local_builds = character(), cfg = read_config()) {
  if (length(local_builds)) ship_local_packages(export_dir, unique(local_builds), cfg)
  augment_metadata(export_dir)
  log_ok("package lists for ", write_app_metadata(export_dir), " app(s)")
  install_site_files(export_dir)
  limits <- check_site_limits(export_dir, cfg)
  for (p in limits$problems) log_err(p)
  log_ok(sprintf("%d files, %.0f MiB, largest %s (%.1f MiB)", limits$files, limits$total_mib,
                 limits$largest$file, limits$largest$mib))
  webr_version <- tryCatch({
    js <- readLines(file.path(export_dir, "shinylive", "webr", "webr.mjs"), warn = FALSE)
    gsub('"', "", regmatches(js, regexpr('"0\\.[0-9]+\\.[0-9]+"', js))[1])
  }, error = function(e) NA)
  image_version <- sub("^v", "", sub("^.*:", "", wasm_build_image(cfg)))
  if (!is.na(webr_version) && !identical(webr_version, image_version)) {
    log_warn("the wasm_build image is for webR ", image_version, " but the site runs webR ",
             webr_version, "; packages built for WebAssembly may not load")
  }
  list(limits = limits,
       versions = list(shinylive_r = as.character(utils::packageVersion("shinylive")),
                       assets = shinylive_assets_version(cfg), webr = webr_version, r = cfg$r_minor))
}
