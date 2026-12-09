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
  # RJDBC and others pass "" when there is nothing to add; rJava ignores it.
  path <- as.character(unlist(path))
  path <- path[!is.na(path) & nzchar(path)]
  known <- basename(as.character(unlist(c(.spec()$options$jars, .spec()$options$classpath))))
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
  .checked(check, .result(.call("new", cls = .class_name(class), args = .positional(...), keep = TRUE), "L"), .jnull())
}

# check = FALSE: a Java exception does not raise an R error; it waits for
# .jgetEx() / .jcheck(), and the call returns a null.
.checked <- function(check, expr, null) {
  if (check) return(expr)
  tryCatch(expr, Throwable = function(e) {
    .STATE$ex <- e$jobj
    null
  })
}

.jcall <- function(obj, returnSig = "V", method, ..., evalArray = TRUE, evalString = TRUE, check = TRUE,
                   interface = "RcallMethod", simplify = FALSE, use.true.class = FALSE) {
  keep <- (startsWith(returnSig, "L") && returnSig != "Ljava/lang/String;") || startsWith(returnSig, "[L")
  args <- .positional(...)
  objsig <- startsWith(returnSig, "L") || startsWith(returnSig, "[")
  r <- .checked(check, if (is.character(obj)) {
    .call("static", cls = .class_name(obj), name = method, args = args, keep = keep)
  } else if (inherits(obj, "jclassName")) {
    .call("static", cls = obj$name, name = method, args = args, keep = keep)
  } else {
    if (is.jnull(obj)) stop("rJava (shim): method ", method, " called on a null reference", call. = FALSE)
    .call("invoke", target = .ref_id(obj), name = method, args = args, keep = keep)
  }, NULL)
  if (identical(returnSig, "V")) return(invisible(NULL))
  if (is.null(r)) return(if (objsig) .jnull() else NULL)
  if (identical(returnSig, "[Ljava/lang/String;")) {
    return(vapply(.result(r, returnSig), function(s) if (is.jnull(s)) NA_character_ else .jstrVal(s), character(1)))
  }
  .result(r, returnSig, simplify = simplify)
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
         else if (startsWith(contents.class, "[")) paste0(if (is.list(x)) "[", contents.class)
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

.jevalArray <- function(obj, rawJNIRefSignature = NULL, silent = FALSE, simplify = FALSE) {
  if (inherits(obj, "jarrayRef")) obj <- obj$values
  if (is.list(obj)) .simplify_list(obj, simplify) else obj
}

# A reference to a String, Integer, Double, Boolean, ... becomes the R value.
.jsimplify <- function(o, promote = FALSE) {
  if (!inherits(o, "jobjRef") || is.jnull(o)) return(o)
  if (!.ref_class(o) %in% paste0("java.lang.", c("String", "Integer", "Double", "Boolean", "Long", "Float", "Short", "Byte", "Character"))) return(o)
  .result(.call("value", target = .ref_id(o)), NULL)
}

.jclass <- function(o, true = TRUE) .ref_class(o)

.jequals <- function(a, b, strict = FALSE) {
  if (is.jnull(a) || is.jnull(b)) return(is.jnull(a) && is.jnull(b))
  isTRUE(.result(.call("invoke", target = .ref_id(a), name = "equals", args = list(b)), "Z"))
}

.jcheck <- function(silent = FALSE) {
  ex <- .STATE$ex
  if (is.null(ex)) return(invisible(FALSE))
  .STATE$ex <- NULL
  if (!silent) .java_error(paste0(.ref_class(ex), ": ", .jcall(ex, "S", "getMessage")), ex)
  invisible(TRUE)
}
.jclear <- function() { .STATE$ex <- NULL; invisible(NULL) }
.jgetEx <- function(clear = FALSE) {
  ex <- .STATE$ex
  if (clear) .STATE$ex <- NULL
  ex
}
.jthrow <- function(exception, message = NULL) {
  if (is.character(exception)) exception <- .jnew(exception, message %||% "")
  .STATE$ex <- exception
  invisible(NULL)
}

`.jfield<-` <- function(o, name, value) {
  if (is.character(o)) .call("sset", cls = .class_name(o), name = name, args = list(value))
  else if (inherits(o, "jclassName")) .call("sset", cls = unclass(o)$name, name = name, args = list(value))
  else .call("set", target = .ref_id(o), name = name, args = list(value))
  o
}

.jinstanceof <- function(o, cl) {
  cls <- if (inherits(cl, "jclassName")) unclass(cl)$name else if (inherits(cl, "jobjRef")) .jcall(cl, "S", "getName") else .class_name(cl)
  if (is.jnull(o)) return(FALSE)
  isTRUE(.result(.call("instanceof", cls = cls, target = .ref_id(o)), "Z"))
}
`%instanceof%` <- function(o, cl) .jinstanceof(o, cl)
.jinherits <- function(o, cl, class.loader = .rJava.class.loader) .jinstanceof(o, cl)

.jreflect <- function(o, what) {
  r <- if (is.character(o)) .call("reflect", cls = .class_name(o), name = what)
       else if (inherits(o, "jclassName")) .call("reflect", cls = unclass(o)$name, name = what)
       else .call("reflect", target = .ref_id(o), name = what)
  .result(r, "[Ljava/lang/String;")
}
.jmethods <- function(o, name = NULL, as.obj = FALSE) {
  m <- .jreflect(o, "methods")
  if (!is.null(name)) m <- m[grepl(paste0("\\.", name, "\\("), m)]
  m
}
.jconstructors <- function(o, as.obj = FALSE) .jreflect(o, "constructors")
.jfields <- function(o, name = NULL, as.obj = FALSE) {
  f <- .jreflect(o, "fields")
  if (!is.null(name)) f <- f[grepl(paste0("\\.", name, "$"), f)]
  f
}

.jfindClass <- function(cl, silent = FALSE, class.loader = .rJava.class.loader) {
  .result(.call("class", cls = .class_name(cl), keep = TRUE), "L")
}

.jvmState <- function() list(initialized = TRUE, state = "attached")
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
  .result(.call("static", cls = cl$name, name = method, args = list(...)))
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
  function(...) .result(.call("invoke", target = .ref_id(x), name = name, args = list(...)))
}

`$<-.jobjRef` <- function(x, name, value) {
  .call("set", target = .ref_id(x), name = name, args = list(value))
  x
}

`$<-.jclassName` <- function(x, name, value) {
  .call("sset", cls = unclass(x)$name, name = name, args = list(value))
  x
}

`$.jclassName` <- function(x, name) {
  if (identical(name, "name")) return(unclass(x)$name)
  cls <- unclass(x)$name
  force(name)
  if (identical(name, "new")) return(function(...) .jnew(cls, ...))
  if (identical(.member(cls, name), "field")) return(.result(.call("sfield", cls = cls, name = name)))
  function(...) .result(.call("static", cls = cls, name = name, args = list(...)))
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
