# reticulate's functions, with its names and arguments.

# `py`: the __main__ module (handle 0 in gallery.py), with conversion on.
py <- NULL
.onLoad <- function(libname, pkgname) {
  main <- .handle(0L, TRUE, c("python.builtin.module"))
  utils::assignInMyNamespace("py", main)
}

.call_handle <- function(h, ...) {
  args <- list(...)
  nm <- names(args) %||% rep("", length(args))
  named <- nzchar(nm)
  .dec(.op("call", list(id = .id(h), args = unname(lapply(args[!named], .enc)),
                        names = I(nm[named]), kwargs = unname(lapply(args[named], .enc)),
                        convert = .conv(h))), .conv(h))
}

import <- function(module, as = NULL, convert = TRUE, delay_load = FALSE) {
  .wrap(.op("import", list(module = module)), convert)
}
import_main <- function(convert = TRUE) .handle(0L, convert, "python.builtin.module")
import_builtins <- function(convert = TRUE) .handle(1L, convert, "python.builtin.module")

py_run_string <- function(code, local = FALSE, convert = TRUE) {
  .op("run", list(code = paste(code, collapse = "\n")))
  invisible(if (isTRUE(convert)) py else import_main(convert = FALSE))
}

py_run_file <- function(file, local = FALSE, convert = TRUE) {
  .op("run", list(code = paste(readLines(file, encoding = "UTF-8", warn = FALSE), collapse = "\n"),
                  file = basename(file)))
  invisible(if (isTRUE(convert)) py else import_main(convert = FALSE))
}

py_eval <- function(code, convert = TRUE) {
  .dec(.op("eval", list(code = code, convert = convert)), convert)
}

# Runs the file in __main__, then copies its top-level names into `envir`
# (functions as callable R functions), as reticulate does.
source_python <- function(file, envir = parent.frame(), convert = TRUE) {
  py_run_file(file)
  for (nm in .dec(.op("main_names"))) {
    assign(nm, .dec(.op("getattr", list(id = 0L, name = nm, convert = convert)), convert), envir = envir)
  }
  invisible(NULL)
}

py_get_attr <- function(x, name, silent = FALSE) {
  h <- .h(x)
  if (silent && !py_has_attr(x, name)) return(NULL)
  .dec(.op("getattr", list(id = .id(h), name = name, convert = FALSE)), FALSE)
}
py_has_attr <- function(x, name) isTRUE(.dec(.op("hasattr", list(id = .id(.h(x)), name = name))))
py_set_attr <- function(x, name, value) {
  .op("setattr", list(id = .id(.h(x)), name = name, value = .enc(value)))
  invisible(x)
}
py_get_item <- function(x, key, silent = FALSE) {
  h <- .h(x)
  out <- tryCatch(.op("getitem", list(id = .id(h), key = .enc(key), convert = .conv(h))),
                  error = function(e) if (silent) NULL else stop(e))
  if (is.null(out)) NULL else .dec(out, .conv(h))
}
py_set_item <- function(x, key, value) {
  .op("setitem", list(id = .id(.h(x)), key = .enc(key), value = .enc(value)))
  invisible(x)
}
py_call <- function(x, ...) .call_handle(.h(x), ...)
py_len <- function(x, default = NULL) .dec(.op("len", list(id = .id(.h(x)))))
py_str <- function(object, ...) .dec(.op("str", list(id = .id(.h(object)), str = TRUE)))
py_repr <- function(object) .dec(.op("str", list(id = .id(.h(object)), str = FALSE)))
py_list_attributes <- function(x) .dec(.op("dir", list(id = .id(.h(x)))))
py_none <- function() py_eval("None", convert = FALSE)

py_capture_output <- function(expr, type = c("stdout", "stderr")) {
  # gallery.py already captures Python's prints per call and R prints them;
  # capture.output() collects those.
  paste(utils::capture.output(force(expr)), collapse = "\n")
}

iterate <- function(it, f = base::identity, simplify = TRUE) {
  items <- py_to_r(import_builtins(convert = FALSE)$list(it))
  out <- lapply(items, f)
  if (simplify && length(out) && all(vapply(out, function(v) is.atomic(v) && length(v) == 1, logical(1)))) unlist(out) else out
}

tuple <- function(..., convert = FALSE) {
  import_builtins(convert = convert)$tuple(list(...))
}
dict <- function(..., convert = FALSE) {
  args <- list(...)
  if (length(args) == 1 && is.list(args[[1]]) && !is_py_object(args[[1]]) && !is.null(names(args[[1]]))) args <- args[[1]]
  r_to_py(args, convert = convert)
}

# ---- Python configuration: the browser has exactly one Python ---------------

py_available <- function(initialize = FALSE) {
  if (!.in_browser() || !nzchar(Sys.getenv("GALLERY_RUNTIMES", ""))) return(FALSE)
  identical(.gallery_boot(), "ready")
}

py_module_available <- function(module) {
  isTRUE(py_eval(sprintf("__import__('importlib.util').util.find_spec(%s) is not None",
                         encodeString(module, quote = "'"))))
}

py_version <- function() numeric_version(py_eval("__import__('platform').python_version()"))

py_config <- function() {
  v <- py_eval("__import__('sys').version")
  structure(list(python = "pyodide (in the browser)", version_string = v,
                 version = py_version(), available = TRUE, forced = "shiny-gallery bundle"),
            class = "py_config")
}

# Packages come from `runtimes: reticulate: options: packages:` in _shinystatic.yml (or found in the app's code),
# loaded before the app starts. py_require() checks they are there.
py_require <- function(packages = NULL, python_version = NULL, ..., exclude_newer = NULL, action = "add") {
  if (!length(packages)) return(invisible(NULL))
  mods <- sub("[<>=!~ \\[].*$", "", packages)
  have <- vapply(mods, function(m) py_module_available(gsub("-", "_", m)), logical(1))
  if (!all(have)) {
    stop("reticulate (shim): Python package(s) ", paste(mods[!have], collapse = ", "),
         " are not loaded in the browser. List them under `runtimes: reticulate: options: ",
         "packages:` in _shinystatic.yml (they must exist as Pyodide packages).", call. = FALSE)
  }
  invisible(NULL)
}

py_install <- function(packages, envname = NULL, ...) {
  stop("reticulate (shim): packages cannot be installed at run time in the browser. ",
       "List them under `runtimes: reticulate: options: packages:` in _shinystatic.yml.", call. = FALSE)
}

# Choosing a Python does nothing in the browser: there is one, Pyodide.
use_python <- function(python, required = NULL) invisible(NULL)
use_virtualenv <- function(virtualenv = NULL, required = NULL) invisible(NULL)
use_condaenv <- function(condaenv = NULL, conda = "auto", required = NULL) invisible(NULL)
use_miniconda <- function(condaenv = NULL, required = NULL) invisible(NULL)
# Reported as existing, so `if (!virtualenv_exists(...)) { create; install }`
# skips straight to using the browser's Python.
virtualenv_exists <- function(envname = NULL) TRUE
virtualenv_create <- function(envname = NULL, ...) invisible(envname)
virtualenv_install <- function(envname = NULL, packages, ...) py_require(packages)

# ---- S3 ------------------------------------------------------------------------

`$.python.builtin.object` <- function(x, name) {
  h <- .h(x)
  .dec(.op("getattr", list(id = .id(h), name = name, convert = .conv(h))), .conv(h))
}
`[[.python.builtin.object` <- function(x, name) {
  if (is.character(name) && inherits(.h(x), "python.builtin.module")) return(`$.python.builtin.object`(x, name))
  py_get_item(x, name)
}
`$<-.python.builtin.object` <- function(x, name, value) {
  py_set_attr(x, name, value)
  x
}
`[[<-.python.builtin.object` <- function(x, name, value) {
  py_set_item(x, name, value)
  x
}
print.python.builtin.object <- function(x, ...) {
  cat(py_str(x), "\n", sep = "")
  invisible(x)
}
as.character.python.builtin.object <- function(x, ...) py_str(x)
length.python.builtin.object <- function(x) {
  tryCatch(py_len(x), error = function(e) 1L)
}
names.python.builtin.object <- function(x) py_list_attributes(x)
