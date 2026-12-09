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
  w <- .wrapped_type(x)
  if (!is.null(w)) {
    v <- as.vector(x@.Data)
    if (length(v) == 1 && !inherits(x, "AsIs")) return(list(t = w, v = if (w %in% c("F", "J")) .num1(v) else v))
    return(list(t = paste0("[", w), v = I(if (w == "F") .num(v) else v)))
  }
  if (is.raw(x)) return(list(t = "[B", v = I(as.integer(x))))
  if (is.factor(x)) x <- as.character(x)
  if (is.list(x)) stop("rJava (shim): a list cannot be passed to Java; use .jarray() for an array", call. = FALSE)
  t <- .type(x)
  if (length(x) == 1 && !inherits(x, "AsIs")) {
    v <- if (t == "D") .num1(x) else if (t == "S" && is.na(x)) NULL else x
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

# One number: NA, NaN and the infinities as the strings RJ.java reads.
.num1 <- function(x) {
  x <- as.numeric(x)
  if (is.nan(x) || is.na(x)) "NaN" else if (is.infinite(x)) if (x > 0) "Inf" else "-Inf" else x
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
  if (is.raw(v)) return(list(t = "[B", v = I(as.integer(v))))
  t <- .wrapped_type(v) %||% .type(v)
  if (isS4(v)) v <- v@.Data
  if (!is.null(x$sig) && grepl("^\\[[DIZJFSTBC]$", x$sig)) t <- substr(x$sig, 2, 2)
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
.result <- function(r, sig = NULL, simplify = FALSE) {
  t <- r$t
  obj_sig <- !is.null(sig) && (startsWith(sig, "L") || startsWith(sig, "[L"))
  switch(t,
    null = if (!is.null(sig) && !obj_sig) NULL else .jnull(),
    obj = .jref(as.integer(r$ref), r$c),
    objarray = .simplify_list(lapply(r$v, .result, sig = "L"), simplify),
    S = as.character(r$v),
    Z = as.logical(r$v),
    I = as.integer(r$v),
    J = ,
    D = .dbl(r$v),
    `[D` = , `[F` = , `[J` = .dbl(r$v),
    `[I` = , `[T` = as.integer(unlist(r$v)),
    `[B` = as.raw(as.integer(unlist(r$v)) %% 256L),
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
  lapply(args, function(a) {
    if (!is.character(a) || length(a) != 1 || is.na(a) || !nzchar(a) || isS4(a)) return(a)
    for (from in names(paths)) {
      to <- paths[[from]]
      for (f in unique(c(from, normalizePath(from, mustWork = FALSE)))) {
        if (identical(a, f) || identical(normalizePath(a, mustWork = FALSE), f)) return(to)
        if (startsWith(a, paste0(f, "/"))) return(paste0(to, substring(a, nchar(f) + 1)))
      }
    }
    .share_file(a)
  })
}

# simplify = TRUE: a rectangular array of arrays becomes a matrix, one row per
# inner array, as rJava's .jevalArray(simplify = TRUE) gives it.
.simplify_list <- function(l, simplify) {
  if (!simplify || !length(l)) return(l)
  if (!all(vapply(l, function(x) is.atomic(x) && !is.null(x), logical(1)))) return(l)
  n <- lengths(l)
  if (length(unique(n)) != 1) return(l)
  do.call(rbind, l)
}

# ---- files shared with Java ------------------------------------------------
#
# R and Java do not share a file system in the page. A string argument that is a
# file R can see is copied to /files/r/<its path> before the call, and Java gets
# that path; a string that looks like a new file in an existing R folder ("out.xlsx",
# "results/x.csv") is mapped the same way. Either is then watched: what Java writes
# there is copied back to R's file after each call. options(shinystatic.rjava.files
# = FALSE) turns this off.

.JROOT <- "/files/r"

.share_file <- function(a) {
  if (isFALSE(getOption("shinystatic.rjava.files")) || !.in_browser() && !isTRUE(getOption("shinystatic.rjava.files"))) return(a)
  if (nchar(a) > 1024 || grepl("^[A-Za-z][A-Za-z0-9+.-]*:", a) || grepl("\n", a)) return(a)
  if (grepl("^/(files|app|str)(/|$)", a)) return(a)
  if (file.exists(a) && !dir.exists(a)) {
    full <- normalizePath(a)
    jp <- paste0(.JROOT, full)
    info <- file.info(full)
    key <- paste(info$size, as.numeric(info$mtime))
    if (!identical(.STATE$pushed[[full]], key)) {
      data <- readBin(full, "raw", info$size)
      st <- .result(.call("putfile", name = jp, args = list(jsonlite::base64_enc(data))), "S")
      .STATE$pushed[[full]] <- key
      .watch(full, jp, st)
    }
    return(jp)
  }
  looks <- grepl("/", a, fixed = TRUE) || grepl("^[^./]+\\.[A-Za-z0-9]{1,5}$", a)
  if (looks && !grepl("^\\s|\\s$", a) && dir.exists(dirname(a))) {
    full <- normalizePath(a, mustWork = FALSE)
    jp <- paste0(.JROOT, full)
    if (is.null(.STATE$watch[[full]])) {
      .call("putfile", name = jp)
      .watch(full, jp, NULL)
    }
    return(jp)
  }
  a
}

.watch <- function(full, jp, state) {
  st <- if (is.character(state) && length(state) == 1 && !is.na(state)) strsplit(state, "\t")[[1]] else c("", "")
  .STATE$watch[[full]] <- list(jp = jp, len = st[1], mt = st[2])
}

# After a call that ran Java code: copy back the watched files Java changed.
.sync_files <- function() {
  w <- .STATE$watch
  if (!length(ls(w))) return(invisible())
  files <- ls(w)
  args <- lapply(files, function(f) paste(w[[f]]$jp, w[[f]]$len, w[[f]]$mt, sep = "\t"))
  r <- .result(.call("sync", args = args), "[Ljava/lang/String;")
  if (!length(r)) return(invisible())
  for (i in seq(1, length(r), by = 4)) {
    full <- substring(r[i], nchar(.JROOT) + 1)
    dir.create(dirname(full), recursive = TRUE, showWarnings = FALSE)
    writeBin(jsonlite::base64_dec(r[i + 3]), full)
    w[[full]]$len <- r[i + 1]
    w[[full]]$mt <- r[i + 2]
    info <- file.info(full)
    .STATE$pushed[[full]] <- paste(info$size, as.numeric(info$mtime))
  }
  invisible()
}
