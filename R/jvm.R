# The JVM in the page (runtimes/cheerpj), wired into an export.
#
# rJava's shim is synchronous: every Java call is a synchronous XHR from the webR
# worker, which the page's service worker forwards to a JVM worker started by the
# page itself (see plans/generalize.md). The build therefore:
#
#   1. puts the jars on the class path: each shipped package that uses rJava
#      brings its java/*.jar (what .jpackage() would load), plus `options: jars:`;
#      a jar over the per-file limit is split (split_runtime_jars());
#   2. turns `options: java_files: {<R path>: <Java path>}` into the files the
#      JVM loads at start (served files under the R path, .partN pieces
#      included) and the `paths:` the shim rewrites in string arguments;
#   3. writes runtimes/cheerpj/jvm.json and adds jvm-host.js to the app's pages;
#   4. appends the service-worker handler (runtimes/sw-runtime.js) to shinylive-sw.js.
# The JVM boots while webR does; _gallery_boot.R waits for it before app.R runs.

JVM_BACKEND <- "cheerpj"
SW_MARKER <- "/* shinystatic: runtime calls (runtimes/sw-runtime.js) */"
# The marker of the earlier, JVM-only handler: a site patched with it is re-patched.
OLD_SW_MARKERS <- "/* shinystatic: JVM calls (runtimes/cheerpj/sw-jvm.js) */"

jvm_runs <- function(runs) Filter(function(r) identical(r$backend, JVM_BACKEND), runs %||% list())

# Jars of shipped packages that use rJava: the java/ folder of the installed
# package (dropped from the package itself by drop_java_payload()).
package_jars <- function(pkgs, lib = project_lib()) {
  rows <- list()
  for (p in unique(pkgs)) {
    dir <- file.path(lib, p, "java")
    if (!dir.exists(dir) || identical(p, "rJava")) next
    d <- read.dcf(file.path(lib, p, "DESCRIPTION"), fields = c("Depends", "Imports"))
    deps <- trimws(sub("\\(.*$", "", unlist(strsplit(paste(d[!is.na(d)], collapse = ","), ","))))
    if (!"rJava" %in% deps) next
    for (j in list.files(dir, pattern = "\\.jar$", full.names = TRUE)) {
      rows[[length(rows) + 1]] <- data.frame(from = normalizePath(j), to = file.path("java", p, basename(j)),
                                             size = file.size(j), stringsAsFactors = FALSE)
    }
  }
  if (length(rows)) do.call(rbind, rows) else NULL
}

# Jars the app itself names in its R code (.jaddClassPath("java/x.jar"),
# .jinit(classpath = ...)) or under `options: jars:`, that exist in its folder:
# they are served (an app file is otherwise inside app.json, where the JVM
# cannot read it) and go on the class path, which is fixed when the page starts.
app_jars <- function(stage, declared = character()) {
  declared <- as.character(declared)
  code <- list.files(stage, pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
  named <- unlist(lapply(code, function(f) {
    m <- regmatches(readLines(f, warn = FALSE), gregexpr("[\"'][^\"']+\\.jar[\"']", readLines(f, warn = FALSE)))
    gsub("^[\"']|[\"']$", "", unlist(m))
  }))
  cand <- unique(c(declared[!startsWith(declared, "files/")], named))
  cand <- sub("^\\./", "", cand)
  cand <- cand[!grepl("^(/|~|[A-Za-z]:)", cand) & file.exists(file.path(stage, cand))]
  if (!length(cand)) return(NULL)
  data.frame(from = normalizePath(file.path(stage, cand)), to = cand, size = file.size(file.path(stage, cand)),
             stringsAsFactors = FALSE)
}

# Before export: jars into the mounts and the class path, java_files into paths.
prepare_jvm <- function(app, staged, local_builds = character(), cfg = read_config()) {
  runs <- staged$runtimes
  idx <- which(vapply(runs %||% list(), function(r) identical(r$backend, JVM_BACKEND), logical(1)))
  if (!length(idx)) return(staged)
  declared <- as.character(unlist(lapply(runs[idx], function(r) unlist(r$options$jars))))
  jars <- rbind(package_jars(local_builds), app_jars(staged$stage, declared))
  if (!is.null(jars)) {
    m <- staged$mounts
    staged$mounts <- rbind(if (!is.null(m)) m[!m$to %in% jars$to, , drop = FALSE], jars)
    log_step(app$id, ": class path gets ", paste(jars$to, collapse = ", "))
  }
  for (i in idx) {
    o <- runs[[i]]$options %||% list()
    own <- as.character(unlist(o$jars))
    own <- own[startsWith(own, "files/") | grepl("^[a-z]+:", own)]   # app-relative ones are in `jars` now
    o$jars <- as.list(unique(c(if (!is.null(jars)) file.path("files", jars$to), own)))
    jf <- o$java_files %||% list()
    paths <- o$paths %||% list()
    for (from in names(jf)) paths[[sub("/+$", "", from)]] <- sub("/+$", "", jf[[from]])
    if (length(paths)) o$paths <- paths
    runs[[i]]$options <- o
  }
  staged$runtimes <- runs
  staged
}

# The files the JVM loads at start, for java_files: every served file under an R
# path, at the same place under the Java path; a split file is listed as its
# parts, which the backend joins in order.
jvm_file_list <- function(java_files, served, split = NULL) {
  out <- list()
  for (from in names(java_files)) {
    dir <- sub("/+$", "", from)
    to <- sub("/+$", "", java_files[[from]])
    under <- served[startsWith(served, paste0(dir, "/"))]
    if (!length(under)) stop("runtimes: rJava: java_files: nothing is served under ", dir,
                             " (add it to files: serve: or files: mount:)")
    for (f in sort(under)) {
      target <- paste0(to, substring(f, nchar(dir) + 1))
      k <- match(f, split$path)
      urls <- if (is.na(k)) file.path("files", f) else sprintf("files/%s.part%d", f, seq_len(split$n[k]) - 1L)
      for (u in urls) out[[length(out) + 1]] <- list(url = u, path = target)
    }
  }
  out
}

# After export: jvm.json next to the runtime, and the host script in the pages.
finish_jvm_export <- function(app_dir, run, served, split = NULL) {
  o <- run$options %||% list()
  files <- c(o$files %||% list(), jvm_file_list(o$java_files %||% list(), served, split))
  spec <- list(appBase = "../../", rj = "rj/rj.jar",
               options = list(version = o$version %||% 8, jars = o$jars %||% list(), files = files))
  dir <- file.path(app_dir, "runtimes", JVM_BACKEND)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  write(jsonlite::toJSON(spec, auto_unbox = TRUE, pretty = TRUE), file.path(dir, "jvm.json"))
  inject_host(app_dir, "runtimes/cheerpj/jvm-host.js")
  invisible(length(files))
}

# Add a runtime's host script (jvm-host.js, js-host.js) to the app's pages. It
# starts the runtime's worker in the page and registers it with the service worker.
inject_host <- function(app_dir, script) {
  pages <- c(index.html = script, `edit/index.html` = paste0("../", script))
  for (page in names(pages)) {
    f <- file.path(app_dir, page)
    if (!file.exists(f)) next
    html <- readLines(f, warn = FALSE)
    if (any(grepl(basename(script), html, fixed = TRUE))) next
    # Before shinylive's own scripts, so the runtime starts while webR loads and
    # the page token exists when the boot step reads it.
    tag <- sprintf('<script src="%s"></script>', pages[[page]])
    at <- grep("<script", html, fixed = TRUE)[1]
    html <- if (is.na(at)) sub("</head>", paste0(tag, "\n</head>"), html, fixed = TRUE) else append(html, tag, at - 1)
    writeLines(html, f)
  }
}

# shinylive-sw.js is shared by every app on the site; the handler only answers
# POSTs to .../__jvm/<token> and .../__js/<token>, so other apps are untouched.
patch_service_worker <- function(export_dir) {
  sw <- file.path(export_dir, "shinylive-sw.js")
  if (!file.exists(sw)) return(invisible("no service worker"))
  js <- readChar(sw, file.size(sw), useBytes = TRUE)
  handler <- readLines(file.path(runtimes_dir(), "sw-runtime.js"), warn = FALSE)
  block <- paste(c("", SW_MARKER, handler, ""), collapse = "\n")
  found <- vapply(c(SW_MARKER, OLD_SW_MARKERS), function(m) regexpr(m, js, fixed = TRUE), integer(1))
  at <- if (any(found > 0)) min(found[found > 0]) else -1L
  if (at > 0) {
    # Re-patch with the current handler: everything from the marker on is ours.
    js <- substr(js, 1, at - 2)
  }
  writeChar(paste0(js, block), sw, eos = NULL, useBytes = TRUE)
  invisible(if (at > 0) "re-patched" else "patched")
}
