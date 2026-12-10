# Served files: large data an app reads, kept out of app.json.
#
# shinylive puts every app file into app.json, which the browser downloads in one
# piece before the app starts, and which must fit the host's per-file limit
# (25 MiB on Cloudflare). Files matching `files: serve:` in gallery.yml are instead
# copied next to the app (apps/<id>/files/<path>), and a few lines at the top of
# the app register each one in webR's file system as a lazy file
# (Emscripten's FS.createLazyFile). R sees the file at its usual relative path,
# and the browser downloads it the first time anything reads it. So readRDS(),
# sf::read_sf(), terra::rast() and so on work unchanged, and data the visitor
# never opens is never downloaded.
#
# Verified 2026-12-05 in shinylive 0.10.12 / webR 0.6.0: the webR worker is
# same-origin at apps/shinylive/webr/webr-worker.js, Module.FS is reachable from
# webr::eval_js(), and readRDS() of a lazy file fetches it on first read.

SERVED_MARKER <- "# ---- shiny-gallery: served data files"

# `files: mount:` entries: data that lives outside the app folder (a gitignored
# cache, a pipeline output, a binary that must not be committed). The stage keeps
# only what git would commit, so these are copied straight from the source folder
# into apps/<id>/files/<to>, and registered like served files.
#
#   mount:
#     - { from: cache/canopy/mosaic_melbourne.vrt, to: cache/canopy/ }
#     - { from: "cache/canopy/14_*.tif", to: cache/canopy/ }
#     - { from: data/gh-cache-melbourne/, to: gh-cache/ }        # a whole folder
#
# `from` is relative to the app's source folder (absolute and ~ paths are used as
# written); a trailing wildcard matches files in that folder; a folder is copied
# recursively. Reserved paths are honoured: a mount is data, never an app file.
resolve_mounts <- function(mounts, source_dir) {
  if (!length(mounts)) return(NULL)
  out <- list()
  add <- function(from, to) {
    if (!file.exists(from) || dir.exists(from)) return(invisible())
    out[[length(out) + 1]] <<- data.frame(from = normalizePath(from), to = to, stringsAsFactors = FALSE)
  }
  for (m in mounts) {
    if (is.character(m)) m <- list(from = m)
    from <- m$from %||% stop("files: mount: every entry needs a `from`")
    raw_to <- m$to %||% ""
    to <- sub("/+$", "", raw_to)                 # "cache/canopy/" -> "cache/canopy"
    under <- function(rel) if (nzchar(to)) file.path(to, rel) else rel
    root <- if (grepl("^([/~]|[A-Za-z]:)", from)) path.expand(dirname(from)) else file.path(source_dir, dirname(from))
    base <- basename(from)
    if (grepl("[*?]", base)) {
      hits <- list.files(root, all.files = TRUE, no.. = TRUE)
      hits <- hits[glob_match(hits, base)]
      if (!length(hits)) log_warn("files: mount: ", from, " matched no files")
      into <- grepl("/$", raw_to) || length(hits) > 1 || !nzchar(raw_to)
      for (h in hits) add(file.path(root, h), if (into) under(h) else to)
      next
    }
    full <- file.path(root, base)
    if (!file.exists(full)) stop("files: mount: ", from, " not found (looked in ", root, ")")
    if (dir.exists(full)) {
      inside <- list.files(full, recursive = TRUE, all.files = TRUE, no.. = TRUE)
      if (!length(inside)) log_warn("files: mount: ", from, " is empty")
      for (f in inside) add(file.path(full, f), under(f))
    } else {
      add(full, if (grepl("/$", raw_to) || !nzchar(raw_to)) under(base) else to)
    }
  }
  if (!length(out)) return(NULL)
  res <- do.call(rbind, out)
  res$size <- file.size(res$from)
  res
}

served_files <- function(stage, serve) {
  if (!length(serve)) return(character())
  all <- list.files(stage, recursive = TRUE, all.files = TRUE)
  all[glob_match(all, serve)]
}

# The lines added to the top of app.R (or global.R): one lazy file per served file.
# webr is looked up by name, because shinylive::export() treats any `webr::` it
# finds as a CRAN package to bundle, and the CRAN package called webr is an
# unrelated one.
served_prelude <- function(id, files, split = NULL) {
  whole <- setdiff(files, split$path)
  quoted <- if (length(whole)) paste0("    ", encodeString(whole, quote = '"'), collapse = ",\n") else character()
  c(
    paste0(SERVED_MARKER, " ", strrep("-", max(0, 78 - nchar(SERVED_MARKER) - 1))),
    "# Added by the gallery build. These files are served next to the app rather than",
    "# inside it, and the browser downloads each one the first time R reads it.",
    "if (identical(R.version$os, \"emscripten\")) local({",
    "  eval_js <- get(\"eval_js\", envir = asNamespace(paste0(\"we\", \"br\")))",
    sprintf("  base <- %s", encodeString(sprintf("../../%s/files/", id), quote = '"')),
    "  files <- c(",
    quoted,
    "  )",
    if (NROW(split)) split_prelude(split),
    "  for (f in files) {",
    "    if (file.exists(f)) next",
    "    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)",
    "    # End with 0: eval_js() converts the result to R, and converting the file node",
    "    # would fail, and would also read it (downloading the file).",
    "    eval_js(sprintf(\"Module.FS.createLazyFile(%s, %s, new URL(%s, self.location).href, true, false); 0\",",
    "      encodeString(normalizePath(dirname(f)), quote = '\"'), encodeString(basename(f), quote = '\"'),",
    "      encodeString(paste0(base, utils::URLencode(f)), quote = '\"')))",
    "  }",
    "})",
    paste0("# ", strrep("-", 77)),
    ""
  )
}

# ---- Files over the per-file limit ------------------------------------------
#
# A served or mounted file bigger than the host allows in one file (25 MiB on
# Cloudflare) is cut into <path>.part0, <path>.part1, ... at export, and the
# prelude registers ONE lazy file at <path> whose bytes come from those parts:
# the first read of a byte in part k downloads part k (synchronous XHR, as
# Emscripten's own lazy files do in the webR worker). R sees a single file, so
# readRDS("cache/melbourne/treetops.rds") is unchanged. Only R reads it this
# way; a runtime backend that fetches a URL itself (CheerpJ) cannot, so runtime
# jars are split by split_runtime_jars() instead.

# The parts plan: one row per served file over `limit`, with its source path.
served_split_plan <- function(staged, served, limit) {
  if (!length(served)) return(NULL)
  from <- vapply(served, function(f) served_source(staged, f), character(1))
  size <- file.size(from)
  over <- !is.na(size) & size > limit
  if (!any(over)) return(NULL)
  # Whole MiB, a fifth under the limit: room for a host that counts headers.
  chunk <- max(1, floor(limit * 0.8 / 1024^2)) * 1024^2
  data.frame(path = served[over], from = unname(from[over]), size = size[over], chunk = chunk,
             n = as.integer(ceiling(size[over] / chunk)), stringsAsFactors = FALSE)
}

served_source <- function(staged, f) {
  if (is.character(staged)) staged <- list(stage = staged)
  m <- staged$mounts
  if (!is.null(m) && f %in% m$to) m$from[match(f, m$to)] else file.path(staged$stage, f)
}

# Prelude lines (inside the served-files local()) for the split files.
split_prelude <- function(split) {
  js <- paste(
    "globalThis.__galleryPartFile = globalThis.__galleryPartFile || function(dir, name, url, size, chunk, n) {",
    "  const parts = new Array(n);",
    "  const part = (k) => {",
    "    if (parts[k]) return parts[k];",
    "    const x = new XMLHttpRequest();",
    "    x.open('GET', url + '.part' + k, false);",
    "    x.responseType = 'arraybuffer';",
    "    x.send(null);",
    "    if (!(x.status >= 200 && x.status < 300)) throw new Error('Could not load ' + url + '.part' + k + ': ' + x.status);",
    "    return (parts[k] = new Uint8Array(x.response));",
    "  };",
    "  const node = Module.FS.createLazyFile(dir, name, url + '.part0', true, false);",
    "  node.contents = { length: size, get(i) { const k = Math.floor(i / chunk); return part(k)[i - k * chunk]; } };",
    "  return 0;",
    "};",
    "0", sep = " ")
  rows <- sprintf("    list(%s, %.0f, %.0f, %dL)", encodeString(split$path, quote = '"'),
                  split$size, split$chunk, split$n)
  c(
    "  # Files over the host's per-file limit, served as .partN pieces (see split_prelude()).",
    sprintf("  eval_js(%s)", encodeString(js, quote = '"')),
    "  for (p in list(",
    paste(rows, collapse = ",\n"),
    "  )) {",
    "    f <- p[[1]]",
    "    if (file.exists(f)) next",
    "    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)",
    "    eval_js(sprintf(\"__galleryPartFile(%s, %s, new URL(%s, self.location).href, %.0f, %.0f, %d)\",",
    "      encodeString(normalizePath(dirname(f)), quote = '\"'), encodeString(basename(f), quote = '\"'),",
    "      encodeString(paste0(base, utils::URLencode(f)), quote = '\"'), p[[2]], p[[3]], p[[4]]))",
    "  }"
  )
}

# Copy a file as <to>.part0 .. .part<n-1>, `chunk` bytes each.
write_parts <- function(from, to, chunk, n) {
  con <- file(from, "rb")
  on.exit(close(con))
  for (k in seq_len(n) - 1L) writeBin(readBin(con, "raw", chunk), paste0(to, ".part", k))
  invisible(paste0(to, ".part", seq_len(n) - 1L))
}

# The runtime prelude: where the backends are served, relative to the app, so a shim can
# load its module from a plain relative URL. Same "../../<id>/" as the served files: the
# app runs inside apps/<id>/app_.../, and eval_js() runs in that frame.
RUNTIME_MARKER <- "# ---- shiny-gallery: runtimes"

runtime_prelude <- function(id, runs) {
  backends <- unique(vapply(runs, function(r) r$backend %||% "", character(1)))
  backends <- backends[nzchar(backends)]
  c(
    paste0(RUNTIME_MARKER, " ", strrep("-", max(0, 78 - nchar(RUNTIME_MARKER) - 1))),
    "# Added by the gallery build. The shims declared under `runtimes:` in gallery.yml",
    sprintf("# load their JavaScript from here: %s", paste(backends, collapse = ", ")),
    sprintf("Sys.setenv(GALLERY_RUNTIMES = %s)",
            encodeString(sprintf("../../%s/runtimes/", id), quote = '"')),
    # The shim reads its own options (jars, data files) from here. Environment
    # variable names cannot carry a dot, so rJava becomes RJAVA.
    vapply(runs, function(r) {
      key <- toupper(gsub("[^A-Za-z0-9]", "_", r$package %||% r$name %||% "runtime"))
      spec <- list(backend = r$backend, options = r$options %||% list())
      sprintf("Sys.setenv(GALLERY_RUNTIME_%s = %s)", key,
              encodeString(as.character(jsonlite::toJSON(spec, auto_unbox = TRUE)),
                           quote = '"'))
    }, character(1)),
    runtime_bridge_lines(),
    paste0("# ", strrep("-", 77)),
    ""
  )
}

# The page's runtime endpoints, for the shims that call a worker in the page
# (rJava: SHINYSTATIC_JVM, V8: SHINYSTATIC_JS). start.js loads shinylive from
# <site>/_ss/<app>/<token>/, so webR's worker runs at an address that carries
# the page's token; the service worker forwards <site>/__jvm/<token> and
# <site>/__js/<token> to that page's workers (runtimes/sw-runtime.js).
# No literal webr:: (shinylive::export() would bundle the unrelated CRAN package).
runtime_bridge_lines <- function() {
  c(
    "if (identical(R.version$os, \"emscripten\")) local({",
    "  u <- get(\"eval_js\", envir = asNamespace(\"webr\"))(\"String(self.location.href)\")",
    "  m <- regmatches(u, regexec(\"^(.*)/_ss/[^/]+/([^/]+)/\", u))[[1]]",
    "  if (length(m) == 3L) Sys.setenv(SHINYSTATIC_JVM = paste0(m[2], \"/__jvm/\", m[3]),",
    "                                 SHINYSTATIC_JS = paste0(m[2], \"/__js/\", m[3]))",
    "})"
  )
}

# A copy of the stage without the served files, with the prelude added, for
# shinylive::export(). The stage itself is left as assessed.
export_source_dir <- function(app, staged, cfg = NULL) {
  if (is.character(staged)) staged <- list(stage = staged)
  stage <- staged$stage
  served <- served_files(stage, app$files$serve)
  mounted <- if (is.null(staged$mounts)) character() else staged$mounts$to
  all_served <- unique(c(served, mounted))
  runs <- staged$runtimes %||% list()
  if (!length(all_served) && !length(runs) && !length(app$files$placeholder)) return(list(dir = stage, served = character()))
  limit <- (cfg %||% read_config())$limits$max_file_mib * 1024^2
  split <- served_split_plan(staged, all_served, limit)
  dir <- ss_work("export-src", app$id)
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE)
  # Served and mounted files are downloaded on demand, never part of app.json,
  # even when the stage has a copy (a native trace run can leave one there).
  keep <- setdiff(list.files(stage, recursive = TRUE, all.files = TRUE), all_served)
  for (f in keep) {
    dir.create(file.path(dir, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(stage, f), file.path(dir, f), copy.date = TRUE)
  }
  has_app_r <- file.exists(file.path(dir, "app.R"))
  boot <- boot_file_lines(app$id, runs)
  prelude <- c(
    if (length(all_served)) served_prelude(app$id, all_served, split) else character(),
    if (length(runs)) runtime_prelude(app$id, runs) else character()
  )
  if (length(boot)) {
    # The app waits for its runtimes: app.R hands back a stand-in app until they
    # are up (boot_wrap_lines()). An app made of ui.R and server.R gets an app.R
    # that builds it the way shiny does.
    writeLines(boot, file.path(dir, BOOT_FILE))
    writeLines(wait_file_lines(), file.path(dir, WAIT_FILE))
    body <- if (has_app_r) readLines(file.path(dir, "app.R"), warn = FALSE) else
      c("# Added by shinystatic: the app is ui.R and server.R (and global.R), as shiny runs them.",
        "shiny:::shinyAppDir_serverR(getwd())")
    writeLines(c(prelude, boot_wrap_lines(body)), file.path(dir, "app.R"))
  } else {
    target <- if (has_app_r) file.path(dir, "app.R") else file.path(dir, "global.R")
    old <- if (file.exists(target)) readLines(target, warn = FALSE) else character()
    writeLines(c(prelude, old), target)
  }
  write_placeholders(dir, app$files$placeholder)
  list(dir = dir, served = all_served, split = split)
}

# After export: put the served and mounted files where the prelude looks for them.
copy_served_files <- function(staged, served, app_export_dir, split = NULL) {
  for (f in served) {
    to <- file.path(app_export_dir, "files", f)
    dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    from <- served_source(staged, f)
    if (f %in% split$path) {
      i <- match(f, split$path)
      write_parts(from, to, split$chunk[i], split$n[i])
    } else {
      file.copy(from, to, overwrite = TRUE, copy.date = TRUE)
    }
  }
  invisible(served)
}
