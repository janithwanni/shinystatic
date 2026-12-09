# rJava's classes, as far as other packages see them: RJDBC declares S4 slots of
# class "jobjRef" (setClass("JDBCConnection", representation(jc = "jobjRef"))),
# and is(x, "jobjRef") must be TRUE for the shim's references.
setOldClass("jobjRef")
setOldClass("jarrayRef")
setOldClass("jclassName")

# Scalars and vectors typed for Java's float, long, byte, short and char, as
# rJava's .jfloat() and friends make them.
setClass("jfloat", contains = "numeric")
setClass("jlong", contains = "numeric")
setClass("jbyte", contains = "integer")
setClass("jshort", contains = "integer")
setClass("jchar", contains = "integer")

.jfloat <- function(x) { storage.mode(x) <- "double"; new("jfloat", x) }
.jlong <- function(x) { storage.mode(x) <- "double"; new("jlong", x) }
.jbyte <- function(x) { storage.mode(x) <- "integer"; new("jbyte", x) }
.jshort <- function(x) { storage.mode(x) <- "integer"; new("jshort", x) }
.jchar <- function(x) {
  if (is.character(x)) {
    if (length(x) != 1L || is.na(x)) stop(".jchar() supports only (non-NA) character vectors of length one (aka strings)")
    x <- utf8ToInt(x)
  }
  storage.mode(x) <- "integer"
  new("jchar", x)
}

# The Java type code of a typed vector, or NULL for a plain R vector.
.wrapped_type <- function(x) {
  if (!isS4(x)) return(NULL)
  codes <- c(jfloat = "F", jlong = "J", jbyte = "B", jshort = "T", jchar = "C")
  for (cls in names(codes)) if (is(x, cls)) return(codes[[cls]])
  NULL
}
