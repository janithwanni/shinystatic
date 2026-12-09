# The user-facing functions.

#' Export Shiny apps as a static site
#'
#' Turns one or more Shiny app folders into a folder of static files that runs
#' entirely in the browser (shinylive and webR), and that any static host can
#' serve. On top of shinylive, it:
#'
#' * ships packages that have no WebAssembly build: pure-R ones as they are,
#'   compiled ones built with Docker (rwasm), local and GitHub ones too;
#' * serves large data files next to the app, downloaded only when read, and
#'   splits files over the host's per-file limit;
#' * runs rJava, reticulate and V8 code through runtimes in the page: a JVM in
#'   WebAssembly (CheerpJ), Python (Pyodide), and the browser's JavaScript;
#' * says up front what cannot run in a browser, and why.
#'
#' Each app may carry a `_shinystatic.yml` with the build settings it needs:
#' `runtimes:`, `files:` (`serve:`, `mount:`, `placeholder:`), `install:`. See
#' the package README.
#'
#' @param app App folders (each with `app.R`, or `ui.R` and `server.R`).
#' @param dest The site folder. Each app goes into `dest/<id>/`; an `index.html`
#'   linking to the apps is written when the folder has none.
#' @param clean Empty `dest` first. Otherwise apps already there are kept.
#' @return The build result of each app, invisibly.
#' @export
export <- function(app = ".", dest = "site", clean = FALSE) {
  specs <- lapply(app, app_spec)
  ids <- vapply(specs, `[[`, "", "id")
  if (anyDuplicated(ids)) stop("Two apps would share the folder ", ids[duplicated(ids)][1], "; set `id:` in _shinystatic.yml")
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  dest <- normalizePath(dest)
  if (clean) unlink(list.files(dest, full.names = TRUE, all.files = TRUE, no.. = TRUE), recursive = TRUE)
  cfg <- read_config()
  cfg$export_dir <- dest
  old <- options(shinystatic.wasm_build = TRUE)
  on.exit(options(old), add = TRUE)
  # shinylive refuses to export into a folder whose copies of its files differ
  # from its assets: put back the originals; they are patched again at the end.
  restore_shinylive_js(dest, cfg)
  ctx <- site_context(cfg)
  results <- list()
  for (s in specs) {
    cli::cli_h2(s$id)
    res <- with_base(s$base, build_app(s$app, cfg, "build", ctx))
    log_problems(res, c("block", "warn"))
    log_result(res)
    results[[s$id]] <- res
  }
  record <- site_record(dest, results)
  cli::cli_h2("Site")
  site <- finish_site(dest, unlist(lapply(record, `[[`, "local_builds")), cfg)
  for (id in names(results)) add_credit_notice(file.path(dest, id), results[[id]]$source$runtimes)
  write_site_index(dest, record)
  tryCatch(check_public_privacy(dest), error = function(e) log_warn(conditionMessage(e)))
  cli::cli_alert_info("Serve it with {.code shinystatic::serve(\"{dest}\")} or any static web server (https or localhost).")
  invisible(structure(results, site = site))
}

#' Check whether apps can run in the browser
#'
#' Stages each app and reports what would stop it, or limit it, in the
#' browser: packages with no WebAssembly build, functions that need a server
#' (system calls, databases, sockets), runtimes it needs (Java, Python, V8),
#' and files over the host's limits. Nothing is exported.
#'
#' @inheritParams export
#' @return The assessment of each app, invisibly.
#' @export
assess <- function(app = ".") {
  specs <- lapply(app, app_spec)
  cfg <- read_config()
  ctx <- site_context(cfg)
  out <- list()
  for (s in specs) {
    cli::cli_h2(s$id)
    res <- with_base(s$base, build_app(s$app, cfg, "assess", ctx))
    log_problems(res)
    log_result(res)
    out[[s$id]] <- res
  }
  invisible(out)
}

#' Serve an exported site locally
#'
#' shinylive needs a service worker, which browsers allow on https and on
#' localhost only, so open the printed localhost address.
#'
#' @param dest The site folder.
#' @param port Port to listen on.
#' @export
serve <- function(dest = "site", port = 8008) {
  if (!requireNamespace("httpuv", quietly = TRUE)) stop("serve() needs the httpuv package")
  dest <- normalizePath(dest, mustWork = TRUE)
  cli::cli_alert_success("Serving {dest} at {.url http://localhost:{port}/} (Ctrl-C to stop)")
  httpuv::runStaticServer(dest, port = port, background = FALSE, browse = interactive())
}

# An app folder and its _shinystatic.yml as the build expects an app: the same
# fields as an entry in the gallery's gallery.yml.
app_spec <- function(dir) {
  dir <- normalizePath(path.expand(dir), mustWork = TRUE)
  cfg_file <- file.path(dir, "_shinystatic.yml")
  app <- if (file.exists(cfg_file)) yaml::read_yaml(cfg_file) %||% list() else list()
  app$id <- app$id %||% slug(basename(dir))
  if (!grepl("^[a-z0-9][a-z0-9-]*$", app$id)) stop("id must be lowercase letters, digits and dashes: ", app$id)
  app$title <- app$title %||% basename(dir)
  app$source <- app$source %||% list(type = "local", path = dir)
  # The staged copy must not include the build config.
  app$files$exclude <- unique(c(unlist(app$files$exclude), "_shinystatic.yml"))
  list(id = app$id, app = app, base = dir)
}

slug <- function(x) {
  x <- gsub("[^a-z0-9]+", "-", tolower(x))
  x <- gsub("^-+|-+$", "", x)
  if (!nzchar(x)) "app" else x
}

# Relative paths in an app's _shinystatic.yml resolve against its own folder.
with_base <- function(base, expr) {
  old <- options(shinystatic.base = base)
  on.exit(options(old))
  force(expr)
}

# Which apps are in a site folder and the local builds each needs, kept in the
# work folder (not the site): the shared package store must keep serving apps
# that were exported earlier.
site_record <- function(dest, results) {
  f <- ss_work("sites", paste0(gsub("[^A-Za-z0-9]+", "_", dest), ".json"))
  rec <- read_json_file(f) %||% list()
  for (id in names(results)) {
    r <- results[[id]]
    if (dir.exists(file.path(dest, id))) {
      rec[[id]] <- list(title = r$title %||% id, status = r$status, local_builds = as.list(unlist(r$local_builds)))
    } else {
      rec[[id]] <- NULL
    }
  }
  rec <- rec[vapply(names(rec), function(id) dir.exists(file.path(dest, id)), logical(1))]
  write_json_file(rec, f)
  rec
}

# A landing page for the folder, unless it already has one of its own (or one
# from an earlier export, which is regenerated).
write_site_index <- function(dest, record) {
  f <- file.path(dest, "index.html")
  marker <- "<!-- shinystatic index -->"
  if (file.exists(f) && !any(grepl(marker, readLines(f, warn = FALSE), fixed = TRUE))) return(invisible(FALSE))
  ids <- names(record)
  if (length(ids) == 1) {
    body <- sprintf('<meta http-equiv="refresh" content="0; url=%s/"><a href="%s/">%s</a>', ids, ids,
                    htmltools::htmlEscape(record[[1]]$title %||% ids))
  } else {
    items <- vapply(ids, function(id) sprintf('<li><a href="%s/">%s</a></li>', id,
                                             htmltools::htmlEscape(record[[id]]$title %||% id)), "")
    body <- paste0("<h1>Shiny apps</h1><ul>", paste(items, collapse = ""), "</ul>")
  }
  writeLines(c("<!doctype html>", marker, '<meta charset="utf-8"><title>Shiny apps</title>', body), f)
  invisible(TRUE)
}
