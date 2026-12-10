# V8 and packages built on it (jsonvalidate, js, rmapshaper), on JavaScript
# contexts the page runs in workers.
library(shiny)
library(V8)
source("check.R")

schema <- '{"type": "object", "properties": {"n": {"type": "integer"}}, "required": ["n"]}'

run_checks <- function() {
  ctx <- v8()
  c(
    check("eval", ctx$eval("1 + 2"), "3"),
    check("assign-get", { ctx$assign("df", mtcars[1:3, 1:2]); ctx$get("df") }, mtcars[1:3, 1:2]),
    check("call", ctx$call("Math.max", 3, 9, 4), 9L),
    check("source", { ctx$source("square.js"); ctx$call("square", 7) }, 49L),
    check("js-function", { ctx$assign("f", JS("function(a) { return a.length; }")); ctx$call("f", list(1, 2, 3)) }, 3L),
    check("json-na", ctx$get(JS("[1, null, 3]")), c(1L, NA, 3L)),
    check("validate", c(ctx$validate("function f() {}"), ctx$validate("function (")), c(TRUE, FALSE)),
    check("error", tryCatch(ctx$eval("throw new Error('boom')"), error = function(e) grepl("boom", conditionMessage(e))), TRUE),
    check("jsonvalidate", c(jsonvalidate::json_validate('{"n": 1}', schema, engine = "ajv"),
                            jsonvalidate::json_validate('{"n": "x"}', schema, engine = "ajv")), c(TRUE, FALSE)),
    check("js-uglify", {
      src <- "function add(first, second) { return first + second; }"
      out <- js::uglify_optimize(src)
      nchar(out) < nchar(src) && ctx$validate(out)
    }, TRUE),
    # Each context has its own global scope.
    check("contexts", {
      a <- v8(); b <- v8()
      a$assign("only_a", 1)
      c(a$eval("typeof only_a"), b$eval("typeof only_a"))
    }, c("number", "undefined")),
    check("reset", { ctx$assign("gone", 1); ctx$reset(); ctx$eval("typeof gone") }, "undefined"),
    # A context R no longer holds is stopped (its worker in the page).
    check("finalizer", { tmp <- v8(); tmp$eval("1"); rm(tmp); invisible(gc()); ctx$eval("2") }, "2"),
    # Promises: awaited on request, and their jobs run before a call returns.
    check("await", ctx$eval("new Promise(function (r) { r(42); })", await = TRUE), "42"),
    check("promise-jobs", {
      ctx$eval("var later = 0; Promise.resolve(5).then(function (v) { later = v; });")
      ctx$get("later")
    }, 5L),
    # rmapshaper delivers its result through an asynchronous callback.
    check("rmapshaper", {
      sq <- sf::st_sf(id = 1, geometry = sf::st_sfc(sf::st_polygon(list(rbind(
        c(0, 0), c(0.5, 0.01), c(1, 0), c(1, 1), c(0, 1), c(0, 0))))))
      nrow(sf::st_coordinates(rmapshaper::ms_simplify(sq, keep = 0.5))) < nrow(sf::st_coordinates(sq))
    }, TRUE)
  )
}

ui <- fluidPage(titlePanel("V8 and friends"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
