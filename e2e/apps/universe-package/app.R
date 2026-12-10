# A CRAN package with compiled code (Fortran) that repo.r-wasm.org does not
# build: the export ships R-universe's WebAssembly build of it, after checking
# that it will load in webR, instead of building it in Docker. Expected values
# are from the same version run natively.
library(shiny)
library(TUWmodel)
source("check.R")

run_checks <- function() {
  data(example_TUWmodel, package = "TUWmodel", envir = environment())
  p <- c(1.02, 1.70, 2, 0, -0.336, 0.934, 121, 2.52, 0.473, 9.06, 142, 50.1, 2.38, 10, 25)
  m <- TUWmodel(prec = apply(P_Vils, 1, mean), airt = apply(T_Vils, 1, mean),
                ep = apply(PET_Vils, 1, mean), area = 1, param = p)
  c(
    check("compiled", is.loaded("hbvmodel", PACKAGE = "TUWmodel"), TRUE),
    check("days", length(m$q), 12053L),
    check("runoff", round(sum(m$q, na.rm = TRUE), 2), 43685.37),
    check("snow", round(mean(m$swe), 2), 88.88)
  )
}

ui <- fluidPage(titlePanel("A compiled package from R-universe"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
