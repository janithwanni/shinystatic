# R values to rJava's argument conventions and Java results back to R.

# A Java object R holds. An environment, so R's garbage collector can tell the
# JVM worker to let the object go (rJava releases its global references the same
# way).
.jref <- function(ref, cls = "java.lang.Object") {
  e <- new.env(parent = emptyenv())
  e$ref <- ref
  e$jclass <- cls
  if (!is.na(ref)) {
    reg.finalizer(e, function(x) .STATE$release <- c(.STATE$release, get("ref", envir = x)))
  }
  class(e) <- "jobjRef"
  e
}

.ref_id <- function(x) get("ref", envir = x)
.ref_class <- function(x) get("jclass", envir = x)

# Typed arguments for shinystatic.RJ (see RJ.java): a length-1 vector is a
# scalar and a longer one an array, as in rJava.
.arg <- function(x) {
  if (is.null(x)) return(list(t = "null"))
  if (inherits(x, "jobjRef")) {
    if (is.na(.ref_id(x))) return(list(t = "null"))
    return(list(t = "ref", i = .ref_id(x)))
  }
  if (inherits(x, "jarrayRef")) return(.jarray_arg(x))
  if (inherits(x, "jclassName")) return(.arg(.result(.call("class", cls = unclass(x)$name, keep = TRUE), "L")))
  if (is.factor(x)) x <- as.character(x)
  if (is.list(x)) stop("rJava (shim): a list cannot be passed to Java; use .jarray() for an array", call. = FALSE)
  t <- .type(x)
  if (length(x) == 1 && !inherits(x, "AsIs")) {
    v <- if (t == "D") .num(x) else if (t == "S" && is.na(x)) NULL else x
    return(list(t = t, v = v))
  }
  list(t = paste0("[", t), v = I(if (t == "D") .num(x) else as.vector(x)))
}

.type <- function(x) {
  if (is.character(x)) "S"
  else if (is.logical(x)) "Z"
  else if (is.integer(x)) "I"
  else if (is.numeric(x)) "D"
  else if (is.raw(x)) stop("rJava (shim): raw vectors (byte[]) are not supported", call. = FALSE)
  else stop("rJava (shim): cannot pass a ", class(x)[1], " to Java", call. = FALSE)
}

# NA, NaN and the infinities do not survive JSON as numbers.
.num <- function(x) {
  x <- as.numeric(x)
  out <- as.list(x)
  out[is.na(x)] <- "NaN"
  out[is.infinite(x) & x > 0] <- "Inf"
  out[is.infinite(x) & x < 0] <- "-Inf"
  if (any(!is.finite(x))) out else x
}

.jarray_arg <- function(x) {
  v <- x$values
  if (is.list(v)) {
    cls <- .sig_class(x$sig %||% "[Ljava/lang/Object;")
    return(list(t = "[L", c = cls, v = lapply(v, .arg)))
  }
  t <- .type(v)
  if (!is.null(x$sig) && grepl("^\\[[DIZJFSTB]$", x$sig)) t <- substr(x$sig, 2, 2)
  if (t == "S" && !is.null(x$sig) && !identical(x$sig, "[Ljava/lang/String;")) t <- "S"
  list(t = paste0("[", t), v = I(if (t %in% c("D", "F")) .num(v) else as.vector(v)))
}

# "[Lcom/x/Y;" -> "com.x.Y"; "com/x/Y" -> "com.x.Y"
.sig_class <- function(sig) {
  s <- sub("^\\[", "", sig)
  s <- sub("^L(.*);$", "\\1", s)
  gsub("/", ".", s, fixed = TRUE)
}

# rJava's class arguments take "java/lang/String" and "java.lang.String" alike.
.class_name <- function(x) gsub("/", ".", x, fixed = TRUE)

# A result from the worker, as rJava's .jcall gives it for `sig`.
.result <- function(r, sig = NULL) {
  t <- r$t
  obj_sig <- !is.null(sig) && (startsWith(sig, "L") || startsWith(sig, "[L"))
  switch(t,
    null = if (!is.null(sig) && !obj_sig) NULL else .jnull(),
    obj = .jref(as.integer(r$ref), r$c),
    objarray = lapply(r$v, .result, sig = "L"),
    S = as.character(r$v),
    Z = as.logical(r$v),
    I = as.integer(r$v),
    J = ,
    D = .dbl(r$v),
    `[D` = , `[F` = , `[J` = .dbl(r$v),
    `[I` = , `[T` = , `[B` = as.integer(unlist(r$v)),
    `[Z` = as.logical(unlist(r$v)),
    `[S` = , `[C` = vapply(r$v, function(s) if (is.null(s)) NA_character_ else s, character(1)),
    stop("rJava (shim): unexpected result type ", t, call. = FALSE)
  )
}

.dbl <- function(v) {
  if (!length(v)) return(numeric())
  vapply(v, function(x) if (is.character(x)) switch(x, `NaN` = NaN, `Inf` = Inf, `-Inf` = -Inf, NA_real_) else as.numeric(x),
         numeric(1), USE.NAMES = FALSE)
}

# R paths that Java will open: GALLERY_RUNTIME_RJAVA's `paths` maps an R path (as
# the app writes it) to the JVM's (a graph store copied into /str). Applies to
# string arguments that are the path or lie under it.
.map_paths <- function(args) {
  paths <- .spec()$options$paths
  if (!length(paths)) return(args)
  lapply(args, function(a) {
    if (!is.character(a) || length(a) != 1 || is.na(a)) return(a)
    for (from in names(paths)) {
      to <- paths[[from]]
      for (f in unique(c(from, normalizePath(from, mustWork = FALSE)))) {
        if (identical(a, f) || identical(normalizePath(a, mustWork = FALSE), f)) return(to)
        if (startsWith(a, paste0(f, "/"))) return(paste0(to, substring(a, nchar(f) + 1)))
      }
    }
    a
  })
}
