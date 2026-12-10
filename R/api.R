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
  # from its assets: put back the originals (sites built by earlier versions
  # carry patched copies).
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
#' It answers HTTP range requests, as static hosts do: CheerpJ (rJava) reads
#' jars by range.
#'
#' @param dest The site folder.
#' @param port Port to listen on.
#' @param base The path the site is served under. Use `"/<repo>/"` to try a
#'   site the way GitHub Pages serves a project site.
#' @export
serve <- function(dest = "site", port = 8008, base = "/") {
  dest <- normalizePath(dest, mustWork = TRUE)
  prefix <- url_prefix(base)
  server <- httpuv::startServer("127.0.0.1", port, list(call = function(req) static_response(dest, prefix, req)))
  on.exit(httpuv::stopServer(server))
  url <- sprintf("http://localhost:%d%s/", port, prefix)
  cli::cli_alert_success("Serving {dest} at {.url {url}} (Ctrl-C to stop)")
  if (interactive()) utils::browseURL(url)
  repeat httpuv::service(1000)
}

url_prefix <- function(base) {
  b <- gsub("^/+|/+$", "", base %||% "")
  if (nzchar(b)) paste0("/", b) else ""
}

MIME_TYPES <- c(
  html = "text/html; charset=utf-8", js = "text/javascript", mjs = "text/javascript",
  css = "text/css", json = "application/json", wasm = "application/wasm",
  svg = "image/svg+xml", png = "image/png", jpg = "image/jpeg", ico = "image/x-icon",
  woff2 = "font/woff2", woff = "font/woff", ttf = "font/ttf", txt = "text/plain",
  py = "text/plain", R = "text/plain", csv = "text/csv", xml = "application/xml",
  jar = "application/java-archive", tgz = "application/gzip", gz = "application/gzip",
  zip = "application/zip", data = "application/octet-stream"
)

# One request to the static server in serve(): a file of `root`, by range when asked.
static_response <- function(root, prefix, req) {
  text <- function(status, body = "", headers = list()) list(status = status, headers = c(list("Content-Type" = "text/plain"), headers), body = body)
  path <- utils::URLdecode(req$PATH_INFO %||% "/")
  if (nzchar(prefix)) {
    if (path != prefix && !startsWith(path, paste0(prefix, "/"))) return(text(404L, "Not found"))
    path <- substring(path, nchar(prefix) + 1)
  }
  if (!nzchar(path)) path <- "/"
  if (grepl("(^|/)\\.\\.(/|$)", path)) return(text(403L, "Forbidden"))
  rel <- gsub("^/+|/+$", "", path)
  file <- if (nzchar(rel)) file.path(root, rel) else root
  if (dir.exists(file)) {
    # app/ and app differ for the page's relative links.
    if (!endsWith(path, "/")) return(text(301L, "", list(Location = paste0(prefix, path, "/"))))
    file <- file.path(file, "index.html")
  }
  if (!file.exists(file) || dir.exists(file)) return(text(404L, "Not found"))
  type <- unname(MIME_TYPES[tools::file_ext(file)])
  if (is.na(type)) type <- "application/octet-stream"
  size <- file.size(file)
  head <- identical(req$REQUEST_METHOD, "HEAD")
  headers <- list("Content-Type" = type, "Accept-Ranges" = "bytes", "Cache-Control" = "no-cache")
  range <- req$HTTP_RANGE %||% ""
  m <- regmatches(range, regexec("^bytes=([0-9]*)-([0-9]*)$", range))[[1]]
  if (length(m) && nzchar(paste0(m[2], m[3]))) {
    start <- if (nzchar(m[2])) as.numeric(m[2]) else max(0, size - as.numeric(m[3]))
    end <- if (nzchar(m[2]) && nzchar(m[3])) min(as.numeric(m[3]), size - 1) else size - 1
    if (start >= size || start > end) return(text(416L, "", list("Content-Range" = sprintf("bytes */%.0f", size))))
    headers <- c(headers, list("Content-Range" = sprintf("bytes %.0f-%.0f/%.0f", start, end, size)))
    if (head) return(head_only(206L, headers, end - start + 1))
    con <- file(file, "rb")
    on.exit(close(con))
    seek(con, start)
    body <- readBin(con, "raw", end - start + 1)
    return(list(status = 206L, headers = headers, body = body))
  }
  if (head) return(head_only(200L, headers, size))
  list(status = 200L, headers = headers, body = c(file = file))
}

# A HEAD answer: the headers a GET would get, and no body. httpuv sends a
# file body even for HEAD; the browser then reads those bytes as the start of
# the next response on the same connection and fails it (an app's lazily
# loaded data files: Emscripten asks HEAD, then GET).
head_only <- function(status, headers, length) {
  list(status = status, headers = c(headers, list("Content-Length" = sprintf("%.0f", length))), body = raw(0))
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
