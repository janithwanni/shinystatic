# The transport to the JVM.
#
# Every Java call is one synchronous request: in the browser a sync XHR from the
# webR worker to .../__jvm/<token>, answered by the page's service worker, which
# forwards it to the JVM worker (runtimes/cheerpj: jvm-host.js, ../sw-runtime.js,
# jvm-worker.js). The webR worker blocks for the call, ~0.3 ms plus the Java
# work, so R reads the result at once, as with the real rJava.
#
# Natively (tests, and the cheerpj harness) the same requests go over HTTP to
# SHINYSTATIC_JVM with curl.

.STATE <- new.env(parent = emptyenv())
.STATE$release <- integer()
.STATE$pushed <- new.env(parent = emptyenv())
.STATE$watch <- new.env(parent = emptyenv())

# The page's JVM endpoint. Lines at the top of app.R set it from the page's
# token (runtime_bridge_lines() in shinystatic's R/served.R).
.jvm_url <- function() {
  url <- Sys.getenv("SHINYSTATIC_JVM", "")
  if (!nzchar(url)) {
    stop("rJava (shim): no JVM in this page. The app has to be built with ",
         "`runtimes: rJava: backend: cheerpj` so the page starts one.", call. = FALSE)
  }
  url
}

# The build's runtime options (jars, paths, ...), as JSON in GALLERY_RUNTIME_RJAVA.
.spec <- function() {
  if (is.null(.STATE$spec)) {
    raw <- Sys.getenv("GALLERY_RUNTIME_RJAVA", "")
    .STATE$spec <- if (nzchar(raw)) jsonlite::fromJSON(raw, simplifyVector = FALSE) else list()
  }
  .STATE$spec
}

.in_browser <- function() identical(R.version$os, "emscripten")

.post <- function(body) {
  url <- .jvm_url()
  if (.in_browser()) {
    js <- sprintf(paste0(
      "(function (u, b) { var x = new XMLHttpRequest(); x.open('POST', u, false); ",
      "x.setRequestHeader('content-type', 'application/json'); x.send(b); ",
      "return x.status + '\\n' + x.responseText; })(%s, %s)"),
      encodeString(url, quote = '"'), encodeString(body, quote = '"'))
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

# One operation: {op: "status"} or {op: "call", call: {...}}. Returns `value`.
.op <- function(msg) {
  res <- .post(as.character(jsonlite::toJSON(msg, auto_unbox = TRUE, null = "null", digits = NA)))
  if (res$status != 200 && !nzchar(res$body)) stop("rJava (shim): the JVM request failed (HTTP ", res$status, ")", call. = FALSE)
  out <- jsonlite::fromJSON(res$body, simplifyVector = FALSE)
  if (!isTRUE(out$ok)) .java_error(out$error %||% "the JVM call failed", out$ex)
  out$value
}

# A Java exception as rJava raises it: the message is "<class>: <text>", and the
# condition carries the exception's simple class names, so tryCatch(...,
# IllegalArgumentException = ...) works as with rJava.
.java_error <- function(text, ex = NULL) {
  cls <- sub(":.*$", "", sub(" <- .*$", "", text))
  simple <- sub("^.*[.$]", "", cls)
  classes <- unique(c(if (grepl("^[A-Za-z_$][A-Za-z0-9_$.]*$", cls)) simple,
                      if (grepl("Exception$", simple)) "Exception",
                      if (grepl("Error$", simple)) "Error", "Throwable", "error", "condition"))
  jobj <- if (inherits(ex, "jobjRef")) ex else if (!is.null(ex)) .jref(as.integer(ex$ref), ex$c) else NULL
  stop(structure(class = classes, list(message = text, call = NULL, jobj = jobj)))
}

# Boot check for the build's _gallery_boot.R: "ready", "pending" or "error: ...".
.gallery_boot <- function() {
  if (!nzchar(Sys.getenv("SHINYSTATIC_JVM", ""))) return("pending")
  s <- tryCatch(.op(list(op = "status")), error = function(e) list(state = "error", error = conditionMessage(e)))
  switch(s$state %||% "pending",
         ready = "ready",
         error = paste("error: the JVM did not start:", s$error %||% "unknown"),
         "pending")
}

.call <- function(kind, cls = NULL, target = 0L, name = NULL, args = list(), keep = FALSE) {
  runs_java <- kind %in% c("new", "static", "invoke", "set", "sset")
  if (runs_java) args <- .map_paths(args)
  typed <- lapply(args, .arg)
  call <- list(kind = kind, cls = cls, target = target, name = name,
               args = as.character(jsonlite::toJSON(unname(typed), auto_unbox = TRUE, null = "null", digits = NA)),
               keep = keep, release = paste(.STATE$release, collapse = ","))
  .STATE$release <- integer()
  value <- .op(list(op = "call", call = call))
  if (runs_java) .sync_files()
  value
}

`%||%` <- function(a, b) if (is.null(a)) b else a
