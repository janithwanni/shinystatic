# The bridge to Python in the browser (runtimes/pyodide).
#
# Pyodide runs in the webR worker itself, so once it has booted a call is a plain
# synchronous function call through eval_js(): R asks, Python answers, nothing
# is polled. Only the boot is asynchronous; the gallery's shinylive patch calls
# .gallery_boot() until it answers "ready" before app.R is sourced (see
# _gallery_boot.R, written by builder/R/served.R).

.STATE <- new.env(parent = emptyenv())

`%||%` <- function(a, b) if (is.null(a)) b else a

.js <- function(code) get("eval_js", envir = asNamespace("webr"))(code)

.q <- function(x) encodeString(enc2utf8(as.character(x)), quote = '"')

.in_browser <- function() identical(R.version$os, "emscripten")

.runtimes_url <- function() {
  url <- Sys.getenv("GALLERY_RUNTIMES", "")
  if (!nzchar(url)) {
    stop("reticulate (shim): this bundle was not built with a Python runtime. Declare it ",
         "in _shinystatic.yml (gallery.yml in the gallery): runtimes: { reticulate: { backend: pyodide } }.", call. = FALSE)
  }
  url
}

.runtime_spec <- function() {
  raw <- Sys.getenv("GALLERY_RUNTIME_RETICULATE", "")
  if (!nzchar(raw)) return(list(options = list()))
  jsonlite::fromJSON(raw, simplifyVector = FALSE)
}

.runtime_up <- function() {
  if (isTRUE(.STATE$up)) return(invisible(TRUE))
  if (!.in_browser()) {
    stop("reticulate (shim): this package only works inside the browser bundle. ",
         "Install the real reticulate for native use.", call. = FALSE)
  }
  # importScripts() is synchronous in webR's (classic) worker.
  .js(sprintf("if (!globalThis.__galleryPy) importScripts(new URL(%s, self.location.href).href); 0",
              .q(paste0(.runtimes_url(), "pyodide/runtime.js"))))
  .STATE$up <- TRUE
  invisible(TRUE)
}

# Start Python (once) and report where it is: "pending", "ready" or "error: ...".
# Called by the gallery before app.R is sourced, and by every call as a guard.
.gallery_boot <- function() {
  if (!.in_browser()) return("ready")
  .runtime_up()
  opts <- .runtime_spec()$options %||% list()
  # The builder copies Pyodide to apps/shinylive/pyodide/, next to the webR
  # worker's folder (apps/shinylive/webr/); `indexURL` may point elsewhere.
  index <- opts$indexURL %||% "../pyodide/"
  if (!grepl("/$", index)) index <- paste0(index, "/")
  pkgs <- as.character(unlist(opts$packages %||% list()))
  .js(sprintf(paste0("globalThis.__galleryPy.boot(new URL(%s, self.location.href).href, ",
                     "JSON.parse(%s), new URL(%s, self.location.href).href)"),
              .q(index), .q(jsonlite::toJSON(I(pkgs))),
              .q(paste0(.runtimes_url(), "pyodide/gallery.py"))))
}

# One operation in gallery.py. Returns the decoded value, or stops with Python's
# error, as reticulate does.
.op <- function(op, payload = list()) {
  state <- .gallery_boot()
  if (!identical(state, "ready")) {
    stop(if (identical(state, "pending"))
      "reticulate (shim): Python is still starting in the browser. The gallery waits for it before the app starts; this call came earlier."
    else paste0("reticulate (shim): Python could not start in the browser (", sub("^error: ", "", state), ")."),
    call. = FALSE)
  }
  json <- as.character(jsonlite::toJSON(payload, auto_unbox = TRUE, null = "null", na = "null", digits = NA))
  out <- jsonlite::fromJSON(.js(sprintf("globalThis.__galleryPy.op(%s, %s, %s)", .q(op), .q(json), .q(getwd()))),
                            simplifyVector = FALSE)
  if (!is.null(out$out)) cat(out$out)
  if (!is.null(out$error)) {
    stop(structure(class = c("python.builtin.Exception", "error", "condition"),
                   list(message = out$error, call = NULL)))
  }
  out$ok
}
