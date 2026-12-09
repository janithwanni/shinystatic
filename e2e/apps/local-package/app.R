# A local package with no WebAssembly build: byte code, S4, R6, internal data,
# installed files and .onLoad, from a package installed by the R that ran the build.
library(shiny)
library(xpkg)
source("check.R")

run_checks <- function() c(
  check("built-by", sub(";.*$", "", packageDescription("xpkg")$Built) != "", TRUE),
  check("function", add(2, 3), 5),
  check("r6", Counter$new()$inc(2)$inc()$n, 3),
  check("s4", shape_area(3), 9),
  check("extdata", ext_lines(), "hello from extdata"),
  check("sysdata", hidden_value(), 42L),
  check("onload", loaded_at(), "onLoad ran")
)

ui <- fluidPage(titlePanel("A local package"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
