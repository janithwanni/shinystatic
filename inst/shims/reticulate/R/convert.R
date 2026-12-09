# Values between R and Python, as reticulate converts them (its "Type
# conversions" table). The Python half is runtimes/pyodide/gallery.py; the
# tagged JSON both sides use is described there.

# ---- handles -----------------------------------------------------------------
#
# A Python object that does not convert lives in gallery.py's handle table; R
# holds an environment with its id (released when R collects it). A callable is
# returned as an R function carrying that environment, so np$mean(x) works.

.handle <- function(id, convert, classes) {
  h <- new.env(parent = emptyenv())
  h$id <- id                  # unclassed yet, so $ is the plain one
  h$convert <- isTRUE(convert)
  if (id > 1) {
    reg.finalizer(h, function(e) try(.release(.id(e)), silent = TRUE), onexit = FALSE)
  }
  class(h) <- unique(c(classes, "python.builtin.object"))
  h
}

.release <- function(id) {
  if (identical(.gallery_boot(), "ready")) .op("release", list(id = id))
}

.wrap <- function(x, convert) {
  h <- .handle(x$id, convert, unlist(x$class))
  if (!isTRUE(x$callable)) return(h)
  f <- function(...) .call_handle(h, ...)
  attr(f, "py_handle") <- h
  class(f) <- class(h)
  f
}

.h <- function(x) {
  if (is.environment(x) && exists("id", envir = x, inherits = FALSE)) return(x)
  h <- attr(x, "py_handle", exact = TRUE)
  if (is.null(h)) stop("not a Python object", call. = FALSE)
  h
}

# The handle's fields, read without `$` (which is the Python attribute lookup).
.id <- function(h) get("id", envir = h, inherits = FALSE)
.conv <- function(h) get("convert", envir = h, inherits = FALSE)

is_py_object <- function(x) inherits(x, "python.builtin.object")

# ---- Python -> R ---------------------------------------------------------------

.atomic <- function(t, v) {
  if (t == "dbl") {
    special <- c(`NaN` = NaN, `Inf` = Inf, `-Inf` = -Inf)
    return(vapply(v, function(e) {
      if (is.null(e)) NA_real_ else if (is.character(e)) special[[e]] else as.numeric(e)
    }, numeric(1)))
  }
  as_t <- switch(t, lgl = as.logical, int = as.integer, chr = as.character)
  proto <- as_t(NA)
  vapply(v, function(e) if (is.null(e)) proto else as_t(e), proto)
}

.dec <- function(x, convert = TRUE) {
  t <- x$t
  switch(t,
    null = NULL,
    obj = .wrap(x, convert),
    lgl = , int = , dbl = , chr = {
      v <- .atomic(t, x$v)
      if (!is.null(x$dim)) dim(v) <- as.integer(unlist(x$dim))
      v
    },
    posixct = {
      v <- as.POSIXct(.atomic("dbl", x$v), origin = "1970-01-01", tz = "UTC")
      v
    },
    date = as.Date(.atomic("dbl", x$v), origin = "1970-01-01"),
    factor = factor(unlist(x$levels)[.atomic("int", x$v)], levels = unlist(x$levels)),
    list = {
      v <- lapply(x$v, .dec, convert = convert)
      if (!is.null(x$names)) names(v) <- unlist(x$names)
      v
    },
    df = {
      cols <- lapply(x$cols, .dec)
      names(cols) <- unlist(x$names)
      df <- data.frame(cols, stringsAsFactors = FALSE, check.names = FALSE)
      if (!is.null(x$rownames)) rownames(df) <- unlist(x$rownames)
      df
    },
    stop("reticulate (shim): cannot convert a Python value of kind ", t, call. = FALSE)
  )
}

# ---- R -> Python ---------------------------------------------------------------

.TYPES <- c(logical = "lgl", integer = "int", double = "dbl", character = "chr")

# An atomic vector's values as JSON-ready data: an array even of length one.
# Doubles keep NaN / Inf apart from NA (as strings), the rest send NA as null.
.values <- function(x) {
  x <- unname(unclass(x))
  attributes(x) <- NULL
  if (is.double(x) && any(!is.finite(x))) {
    v <- as.list(x)
    bad <- which(!is.finite(x))
    v[bad] <- ifelse(is.nan(x[bad]), "NaN", ifelse(is.na(x[bad]), "NA", ifelse(x[bad] > 0, "Inf", "-Inf")))
    return(v)
  }
  I(x)
}

.enc <- function(x) {
  if (is.null(x)) return(list(t = "null"))
  if (is_py_object(x)) return(list(t = "obj", id = .id(.h(x))))
  if (is.function(x)) {
    stop("reticulate (shim): R functions cannot be passed to Python in the browser bundle ",
         "(Python cannot call back into R here).", call. = FALSE)
  }
  if (is.data.frame(x)) {
    cols <- lapply(x, function(col) {
      if (is.factor(col)) return(list(t = "factor", levels = I(levels(col)), v = .values(as.integer(col))))
      if (inherits(col, c("Date", "POSIXt"))) col <- as.character(col)
      list(t = .type_of(col), v = .values(col))
    })
    rn <- if (.row_names_info(x) > 0) I(rownames(x)) else NULL
    return(list(t = "df", names = I(names(x)), cols = unname(cols), rownames = rn))
  }
  if (is.factor(x)) return(list(t = "factor", levels = I(levels(x)), v = .values(as.integer(x))))
  if (inherits(x, c("Date", "POSIXt"))) x <- as.character(x)
  if (is.atomic(x)) {
    t <- .type_of(x)
    if (!is.null(dim(x))) return(list(t = "array", type = t, dim = I(dim(x)), v = .values(x)))
    nm <- names(x)
    scalar <- length(x) == 1 && is.null(nm) && !inherits(x, "AsIs")
    return(list(t = t, v = .values(x), scalar = scalar, names = if (!is.null(nm)) I(nm)))
  }
  if (is.list(x)) {
    nm <- names(x)
    return(list(t = "list", v = unname(lapply(x, .enc)), names = if (!is.null(nm)) I(nm)))
  }
  stop("reticulate (shim): cannot convert an R ", class(x)[1], " to Python", call. = FALSE)
}

.type_of <- function(x) {
  t <- .TYPES[typeof(x)]
  if (is.na(t)) {
    stop("reticulate (shim): ", typeof(x), " vectors cannot be converted to Python in the browser bundle",
         call. = FALSE)
  }
  unname(t)
}

py_to_r <- function(x) UseMethod("py_to_r")
py_to_r.default <- function(x) x
py_to_r.python.builtin.object <- function(x) .dec(.op("to_r", list(id = .id(.h(x)))))

r_to_py <- function(x, convert = FALSE) {
  if (is_py_object(x)) return(x)
  .wrap(.op("from_r", list(value = .enc(x))), convert)
}
