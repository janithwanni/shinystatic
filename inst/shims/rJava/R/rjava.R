# rJava's API, synchronous, over the JVM in the page (see bridge.R).

.rJava.class.loader <- NULL

.jinit <- function(classpath = NULL, parameters = getOption("java.parameters"), ..., silent = FALSE, force.init = FALSE) {
  if (length(classpath)) .check_class_path(classpath)
  invisible(0L)
}

# The class path is fixed when the page starts the JVM: the build puts every jar
# it can see there (the `java/` folder of each package that calls .jpackage(),
# the jars the app names, `runtimes: rJava: options: jars:`). Adding one later is
# fine only if it is already there.
.jaddClassPath <- function(path, class.loader = .rJava.class.loader) {
  .check_class_path(path)
  invisible(NULL)
}

.jclassPath <- function() unlist(.spec()$options$jars %||% list())

.check_class_path <- function(path) {
  known <- basename(unlist(c(.spec()$options$jars, .spec()$options$classpath)))
  missing <- path[!basename(path) %in% known & !grepl("\\*$", path)]
  if (length(missing) && !identical(Sys.getenv("SHINYSTATIC_JVM_LAX"), "1")) {
    stop("rJava (shim): ", paste(missing, collapse = ", "), " is not on the JVM's class path. ",
         "In the browser the class path is fixed when the page starts: add the jar to ",
         "`runtimes: rJava: options: jars:` in the build config.", call. = FALSE)
  }
}

.jpackage <- function(name, jars = "*", morePaths = "", nativeLibrary = FALSE, lib.loc = NULL,
                      parameters = getOption("java.parameters"), own.loader = FALSE) {
  invisible(TRUE)
}

.jnew <- function(class, ..., check = TRUE, silent = !check, class.loader = .rJava.class.loader) {
  .result(.call("new", cls = .class_name(class), args = .map_paths(list(...)), keep = TRUE), "L")
}

.jcall <- function(obj, returnSig = "V", method, ..., evalArray = TRUE, evalString = TRUE, check = TRUE,
                   interface = "RcallMethod", simplify = FALSE, use.true.class = FALSE) {
  keep <- (startsWith(returnSig, "L") && returnSig != "Ljava/lang/String;") || startsWith(returnSig, "[L")
  args <- .map_paths(.positional(...))
  r <- if (is.character(obj)) {
    .call("static", cls = .class_name(obj), name = method, args = args, keep = keep)
  } else if (inherits(obj, "jclassName")) {
    .call("static", cls = obj$name, name = method, args = args, keep = keep)
  } else {
    if (is.jnull(obj)) stop("rJava (shim): method ", method, " called on a null reference", call. = FALSE)
    .call("invoke", target = .ref_id(obj), name = method, args = args, keep = keep)
  }
  if (identical(returnSig, "V")) return(invisible(NULL))
  if (identical(returnSig, "[Ljava/lang/String;")) {
    return(vapply(.result(r, returnSig), function(s) if (is.jnull(s)) NA_character_ else .jstrVal(s), character(1)))
  }
  .result(r, returnSig)
}

# rJava passes only unnamed arguments to Java: ghroute writes
# .jcall(..., class.loader = .rJava.class.loader), and that is not a parameter.
.positional <- function(...) {
  a <- list(...)
  if (is.null(names(a))) a else unname(a[!nzchar(names(a))])
}

.jfield <- function(o, sig = NULL, name, true.class = is.null(sig), convert = TRUE) {
  keep <- !convert || (!is.null(sig) && startsWith(sig, "L") && sig != "Ljava/lang/String;")
  r <- if (is.character(o)) .call("sfield", cls = .class_name(o), name = name, keep = keep)
       else if (inherits(o, "jclassName")) .call("sfield", cls = o$name, name = name, keep = keep)
       else .call("field", target = .ref_id(o), name = name, keep = keep)
  .result(r, sig)
}

.jarray <- function(x, contents.class = NULL, dispatch = FALSE) {
  sig <- if (is.null(contents.class)) NULL
         else if (startsWith(contents.class, "[")) contents.class
         else if (is.list(x)) paste0("[L", contents.class, ";")
         else paste0("[", contents.class)
  structure(list(values = if (is.list(x)) unname(x) else unname(as.vector(x)), sig = sig), class = "jarrayRef")
}

# rJava's .jcast changes the signature R calls with. For an array built with
# .jarray() that is its element type, which reflection needs ([LProfile; is not
# Object[]); for an object, dispatch is by the object's real class anyway.
.jcast <- function(obj, new.class = "java/lang/Object", check = FALSE, convert.array = FALSE) {
  if (inherits(obj, "jarrayRef")) {
    obj$sig <- if (startsWith(new.class, "[")) new.class else paste0("[L", new.class, ";")
  }
  obj
}

.jnull <- function(class = "java/lang/Object") .jref(NA_integer_, .class_name(class))

is.jnull <- function(x) is.null(x) || (inherits(x, "jobjRef") && is.na(.ref_id(x)))

.jstrVal <- function(obj) {
  if (is.character(obj)) return(obj)
  if (is.jnull(obj)) return(NA_character_)
  .result(.call("invoke", target = .ref_id(obj), name = "toString"), "S")
}

.jevalArray <- function(obj, rawJNIRefSignature = NULL, silent = FALSE, simplify = FALSE) obj

.jsimplify <- function(o, promote = FALSE) o

.jclass <- function(o, true = TRUE) .ref_class(o)

.jequals <- function(a, b, strict = FALSE) {
  if (is.jnull(a) || is.jnull(b)) return(is.jnull(a) && is.jnull(b))
  isTRUE(.result(.call("invoke", target = .ref_id(a), name = "equals", args = list(b)), "Z"))
}

.jcheck <- function(silent = FALSE) invisible(FALSE)
.jclear <- function() invisible(NULL)
.jgetEx <- function(clear = FALSE) NULL
.jgc <- function(R.gc = TRUE, ...) {
  if (R.gc) gc()
  if (length(.STATE$release)) .call("release")
  invisible(NULL)
}

.jengine <- function(start = FALSE, silent = FALSE) .jnull()

.javailable <- function(...) TRUE

# J("java.lang.Math")$max(1, 2), J("java.lang.Math", "max", 1, 2)
J <- function(class, method, ...) {
  cl <- structure(list(name = .class_name(class)), class = "jclassName")
  if (missing(method)) return(cl)
  .result(.call("static", cls = cl$name, name = method, args = .map_paths(list(...))))
}

# As rJava's `$`: x$name is the value of a field, or a function calling a method
# (whose result is converted as rJava does: strings, numbers and arrays become R
# values, other objects stay references). Which one is asked of the JVM once per
# class and name.
.member <- function(cls, name, target = 0L) {
  key <- paste0(cls, "$", name, if (identical(target, 0L)) "@static")
  if (is.null(.STATE$members[[key]])) {
    if (is.null(.STATE$members)) .STATE$members <- new.env(parent = emptyenv())
    .STATE$members[[key]] <- .result(.call("member", cls = cls, target = target, name = name), "S")
  }
  .STATE$members[[key]]
}

`$.jobjRef` <- function(x, name) {
  if (name %in% c("ref", "jclass")) return(get(name, envir = x))
  if (is.jnull(x)) stop("rJava (shim): `$` on a null reference", call. = FALSE)
  force(name)
  if (identical(.member(.ref_class(x), name, .ref_id(x)), "field")) {
    return(.result(.call("field", target = .ref_id(x), name = name)))
  }
  function(...) .result(.call("invoke", target = .ref_id(x), name = name, args = .map_paths(list(...))))
}

`$.jclassName` <- function(x, name) {
  if (identical(name, "name")) return(unclass(x)$name)
  cls <- unclass(x)$name
  force(name)
  if (identical(.member(cls, name), "field")) return(.result(.call("sfield", cls = cls, name = name)))
  function(...) .result(.call("static", cls = cls, name = name, args = .map_paths(list(...))))
}

print.jobjRef <- function(x, ...) {
  if (is.jnull(x)) print("Java-Object<null>") else print(paste0("Java-Object{", .jstrVal(x), "}"))
  invisible(x)
}

print.jclassName <- function(x, ...) {
  cat("[1] \"Java-Class-Name: ", unclass(x)$name, "\"\n", sep = "")
  invisible(x)
}

toString.jobjRef <- function(x, ...) .jstrVal(x)
as.character.jobjRef <- function(x, ...) .jstrVal(x)
