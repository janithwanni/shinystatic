# V8's API on JavaScript contexts in the page (runtimes/js).
#
# The real package's WebAssembly build needs a cross-origin-isolated page (it
# uses webR's synchronous postMessage, which needs SharedArrayBuffer); shinylive
# pages are not. So each context is a worker the page starts, and every call is
# one synchronous XHR from the webR worker, which the page's service worker
# forwards to it, as rJava's calls reach the JVM. R blocks for the call and
# reads the result at once, as with the real V8.
#
# A context has its own global scope, and its Promise jobs run before a call
# answers, so libraries that deliver results through Promises or callbacks
# (rmapshaper) work, and so does await = TRUE. The functions below follow V8
# 8.x's own R code (v8(), JS(), get_json_output()) so that arguments,
# conversions and `undefined` behave the same. What still differs is listed in
# runtimes/js/README.md.

.STATE <- new.env(parent = emptyenv())

.in_browser <- function() identical(R.version$os, "emscripten")

# The page's endpoint. Lines at the top of app.R set it from the page's token
# (runtime_bridge_lines() in shinystatic's R/served.R).
.js_url <- function() {
  url <- Sys.getenv("SHINYSTATIC_JS", "")
  if (!nzchar(url)) {
    if (!.in_browser()) {
      stop("V8 (shim): this package only works inside a shinystatic site. ",
           "Install the real V8 for native use.", call. = FALSE)
    }
    stop("V8 (shim): no JavaScript runtime in this page. The app has to be built with ",
         "`runtimes: V8: backend: js` so the page starts one.", call. = FALSE)
  }
  url
}

.q <- function(x) encodeString(enc2utf8(as.character(x)), quote = '"')

.post <- function(body) {
  url <- .js_url()
  if (.in_browser()) {
    js <- sprintf(paste0(
      "(function (u, b) { var x = new XMLHttpRequest(); x.open('POST', u, false); ",
      "x.setRequestHeader('content-type', 'application/json'); x.send(b); ",
      "return x.status + '\\n' + x.responseText; })(%s, %s)"), .q(url), .q(body))
    out <- get("eval_js", envir = asNamespace("webr"))(js)
  } else {
    h <- curl::new_handle(post = TRUE, postfields = body)
    curl::handle_setheaders(h, `content-type` = "application/json")
    r <- curl::curl_fetch_memory(url, handle = h)
    out <- paste0(r$status_code, "\n", rawToChar(r$content))
  }
  nl <- regexpr("\n", out, fixed = TRUE)
  list(status = as.integer(substr(out, 1, nl - 1)), body = substr(out, nl + 1, nchar(out)))
}

# One op on the runtime (runtimes/js/index.js); returns its value or stops.
# An evaluation's value is {ok, undef, console} or {error, console}.
.op <- function(op, ...) {
  msg <- list(op = op, ...)
  res <- .post(as.character(jsonlite::toJSON(msg, auto_unbox = TRUE, null = "null")))
  if (!nzchar(res$body)) stop("V8 (shim): the JavaScript request failed (HTTP ", res$status, ")", call. = FALSE)
  out <- jsonlite::fromJSON(res$body, simplifyVector = FALSE)
  if (!isTRUE(out$ok)) stop("V8 (shim): ", out$error %||% "the JavaScript runtime failed", call. = FALSE)
  value <- out$value
  if (is.list(value)) {
    if (length(value$console)) cat(unlist(value$console), sep = "\n")
    if (!is.null(value$error)) stop(value$error, call. = FALSE)
  }
  value
}

`%||%` <- function(a, b) if (is.null(a)) b else a

join <- function(src) paste(src, collapse = "\n")

get_json_output <- function(json, ...) {
  if (!length(json) || identical(json, "undefined")) invisible() else jsonlite::fromJSON(json, ...)
}

get_str_output <- function(str) if (identical(str, "undefined")) invisible(str) else str

v8 <- function(global = "global", console = TRUE, ...) {
  private <- environment()
  context <- NULL
  evaluate_js <- function(src, serialize = FALSE, await = FALSE) {
    out <- .op("eval", ctx = private$context, src = join(src),
               mode = if (isTRUE(serialize)) "json" else "string", await = isTRUE(await))
    get_str_output(if (isTRUE(out$undef)) "undefined" else out$ok)
  }
  this <- local({
    eval <- function(src, serialize = FALSE, await = FALSE) {
      evaluate_js(src, serialize = serialize, await = await)
    }
    validate <- function(src) {
      isTRUE(.op("validate", src = join(src)))
    }
    call <- function(fun, ..., auto_unbox = TRUE, await = FALSE, simplify = TRUE) {
      stopifnot(is.character(fun))
      stopifnot(this$validate(c("fun=", fun)))
      jsargs <- list(...)
      if (!is.null(names(jsargs))) stop("Named arguments are not supported in JavaScript.")
      jsargs <- vapply(jsargs, function(x) {
        if (is.raw(x)) stop("V8 (shim): raw vectors (typed arrays) are not supported in the browser.", call. = FALSE)
        if (is.atomic(x) && inherits(x, "JS_EVAL")) as.character(x) else as.character(jsonlite::toJSON(x, auto_unbox = auto_unbox))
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
      if (is.raw(value)) stop("V8 (shim): raw vectors (typed arrays) are not supported in the browser.", call. = FALSE)
      obj <- if (inherits(value, "JS_EVAL")) value else jsonlite::toJSON(value, auto_unbox = auto_unbox, ...)
      invisible(evaluate_js(paste("var", name, "=", obj)))
    }
    reset <- function() {
      # A fresh context, as V8's reset() makes one.
      if (is.null(private$context)) private$context <- .op("create")
      else .op("reset", ctx = private$context)
      if (length(global)) evaluate_js(paste("var", global, "= this;", collapse = "\n"))
      invisible()
    }
    console <- function() {
      stop("V8 (shim): the interactive console is not available in the browser.", call. = FALSE)
    }
    reset()
    # Each context is a worker in the page: stop it when R lets go of the context.
    reg.finalizer(private, function(e) {
      if (!is.null(e$context)) tryCatch(.op("destroy", ctx = e$context), error = function(err) NULL)
    })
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
  list(version = "browser (shinystatic shim)", numeric_version = numeric_version("0.0"))
}

print.V8 <- function(x, ...) {
  cat("<V8 context: the browser's JavaScript engine (shinystatic shim)>\n")
  cat(paste0(" $", sort(setdiff(ls(x), "reset")), "()"), "\n")
  invisible(x)
}
