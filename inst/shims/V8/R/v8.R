# V8's API on the webR worker's own JavaScript engine (runtimes/js/runtime.js).
#
# The real package's WebAssembly build needs a cross-origin-isolated page (it
# uses webR's synchronous postMessage, which needs SharedArrayBuffer); the
# gallery's pages are not. Here nothing has to wait: eval_js() is synchronous
# and the JavaScript runs in the same worker as R. The functions below follow
# V8 8.x's own R code (v8(), JS(), get_json_output()) so that arguments,
# conversions and `undefined` behave the same. What differs is listed in
# runtimes/js/README.md; the shim stops with a clear message for each.

.STATE <- new.env(parent = emptyenv())

.js <- function(code) get("eval_js", envir = asNamespace("webr"))(code)

.runtime_up <- function() {
  if (isTRUE(.STATE$up)) return(invisible(TRUE))
  if (!identical(R.version$os, "emscripten")) {
    stop("V8 (shim): this package only works inside the browser bundle. ",
         "Install the real V8 for native use.", call. = FALSE)
  }
  base <- Sys.getenv("GALLERY_RUNTIMES", "")
  if (!nzchar(base)) {
    stop("V8 (shim): GALLERY_RUNTIMES is not set. Declare the runtime in _shinystatic.yml (gallery.yml in the gallery): ",
         "runtimes: { V8: { backend: js } }.", call. = FALSE)
  }
  # importScripts() is synchronous in webR's (classic) worker.
  .js(sprintf("if (!globalThis.__galleryJS) importScripts(new URL(%s, self.location.href).href); 0",
              .q(paste0(base, "js/runtime.js"))))
  .STATE$up <- TRUE
  invisible(TRUE)
}

.q <- function(x) encodeString(enc2utf8(as.character(x)), quote = '"')

# One op on runtime.js; returns the decoded {"ok": ...} answer or stops.
.op <- function(op, ...) {
  .runtime_up()
  args <- vapply(list(...), function(a) if (is.numeric(a)) format(a, scientific = FALSE) else .q(a), character(1))
  out <- jsonlite::fromJSON(.js(sprintf("globalThis.__galleryJS.%s(%s)", op, paste(args, collapse = ", "))),
                            simplifyVector = FALSE)
  if (!is.null(out$error)) stop(out$error, call. = FALSE)
  if (length(out$console)) cat(unlist(out$console), sep = "\n")
  out
}

join <- function(src) paste(src, collapse = "\n")

get_json_output <- function(json, ...) {
  if (!length(json) || identical(json, "undefined")) invisible() else fromJSON(json, ...)
}

get_str_output <- function(str) if (identical(str, "undefined")) invisible(str) else str

no_await <- function(await) {
  if (isTRUE(await)) {
    stop("V8 (shim): await = TRUE needs to wait for a Promise, and the browser bundle ",
         "cannot block. Resolve the Promise in JavaScript and read the result later.", call. = FALSE)
  }
}

v8 <- function(global = "global", console = TRUE, ...) {
  private <- environment()
  context <- NULL
  evaluate_js <- function(src, serialize = FALSE, await = FALSE) {
    no_await(await)
    out <- .op("eval", private$context, join(src), if (isTRUE(serialize)) "json" else "string")
    get_str_output(if (isTRUE(out$undef)) "undefined" else out$ok)
  }
  this <- local({
    eval <- function(src, serialize = FALSE, await = FALSE) {
      evaluate_js(src, serialize = serialize, await = await)
    }
    validate <- function(src) {
      isTRUE(.op("validate", join(src))$ok)
    }
    call <- function(fun, ..., auto_unbox = TRUE, await = FALSE, simplify = TRUE) {
      stopifnot(is.character(fun))
      stopifnot(this$validate(c("fun=", fun)))
      jsargs <- list(...)
      if (!is.null(names(jsargs))) stop("Named arguments are not supported in JavaScript.")
      jsargs <- vapply(jsargs, function(x) {
        if (is.raw(x)) stop("V8 (shim): raw vectors (typed arrays) are not supported in the browser bundle.", call. = FALSE)
        if (is.atomic(x) && inherits(x, "JS_EVAL")) as.character(x) else as.character(toJSON(x, auto_unbox = auto_unbox))
      }, character(1))
      src <- paste0("(", fun, ")(", paste(jsargs, collapse = ","), ");")
      get_json_output(evaluate_js(src, serialize = TRUE, await = await), simplifyVector = simplify)
    }
    source <- function(file) {
      evaluate_js(readLines(file, encoding = "UTF-8", warn = FALSE))
    }
    get <- function(name, ..., await = FALSE) {
      stopifnot(is.character(name))
      get_json_output(evaluate_js(name, serialize = TRUE, await = await), ...)
    }
    assign <- function(name, value, auto_unbox = TRUE, ...) {
      stopifnot(is.character(name))
      if (is.raw(value)) stop("V8 (shim): raw vectors (typed arrays) are not supported in the browser bundle.", call. = FALSE)
      obj <- if (inherits(value, "JS_EVAL")) value else toJSON(value, auto_unbox = auto_unbox, ...)
      invisible(evaluate_js(paste("var", name, "=", obj)))
    }
    reset <- function() {
      if (!is.null(private$context)) .op("reset", private$context)
      if (is.null(private$context)) {
        made <- .op("create")
        private$context <- made$ok
        if (made$contexts > 1 && !isTRUE(.STATE$warned)) {
          .STATE$warned <- TRUE
          warning("V8 (shim): in the browser bundle every V8 context shares one global scope; ",
                  "this context can see the others' globals.", call. = FALSE)
        }
      }
      if (length(global)) evaluate_js(paste("var", global, "= this;", collapse = "\n"))
      invisible()
    }
    console <- function() {
      stop("V8 (shim): the interactive console is not available in the browser bundle.", call. = FALSE)
    }
    reset()
    lockEnvironment(environment(), TRUE)
    structure(environment(), class = c("V8", "environment"))
  })
}

new_context <- v8

JS <- function(...) {
  x <- c(...)
  if (is.null(x)) return()
  if (!is.character(x)) stop("The arguments for JS() must be a chraracter vector")
  x <- paste(x, collapse = "\n")
  structure(x, class = unique(c("JS_EVAL", oldClass(x))))
}

engine_info <- function() {
  list(version = "browser (shiny-gallery shim)", numeric_version = numeric_version("0.0"))
}

print.V8 <- function(x, ...) {
  cat("<V8 context: the browser's JavaScript engine (shiny-gallery shim)>\n")
  cat(paste0(" $", sort(setdiff(ls(x), "reset")), "()"), "\n")
  invisible(x)
}
