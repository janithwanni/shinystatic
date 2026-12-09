add <- function(x, y = 1) { s <- 0; for (v in c(x, y)) s <- s + v; s }
Counter <- R6::R6Class("Counter", public = list(n = 0, inc = function(by = 1) { self$n <- self$n + by; invisible(self) }))
setClass("Square", representation(side = "numeric"))
setGeneric("area", function(shape) standardGeneric("area"))
setMethod("area", "Square", function(shape) shape@side^2)
shape_area <- function(side) area(new("Square", side = side))
ext_lines <- function() readLines(system.file("extdata", "hello.txt", package = "xpkg"))
hidden_value <- function() .hidden$answer
lazy_sum <- function(...) Reduce(`+`, list(...), accumulate = FALSE)
.state <- new.env()
loaded_at <- function() .state$loaded
.onLoad <- function(libname, pkgname) .state$loaded <- "onLoad ran"
