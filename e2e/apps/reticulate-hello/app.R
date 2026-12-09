# reticulate in the browser: the common calls an app makes on Python, here
# Pyodide running in the webR worker. Each line of output is "name: ok: value"
# or "name: error: message", so a probe can read it.
#
# numpy is imported at the top level, before the server starts: the gallery
# waits for Python to boot before it sources this file.

library(shiny)
library(reticulate)

np <- import("numpy")
pd <- import("pandas")
source_python("stats.py")

try_line <- function(name, expr) {
  v <- tryCatch(paste(format(expr), collapse = " "), error = function(e) paste("error:", conditionMessage(e)))
  if (!startsWith(v, "error:")) v <- paste("ok:", v)
  sprintf("%s: %s", name, gsub("\n", " ", v))
}

run_python <- function() {
  c(
    try_line("run-string", { py_run_string("greeting = 'hi from ' + __import__('sys').version.split()[0]"); py$greeting }),
    try_line("numpy", np$mean(c(1, 2, 3.5))),
    try_line("matrix", dim(np$ones(c(2L, 3L)))),
    try_line("pandas", { df <- py_to_r(r_to_py(mtcars[1:5, c("mpg", "cyl")])$groupby("cyl")$mean()); round(df$mpg, 2) }),
    try_line("source-python", unlist(summarise(c(2, 4, 4, 4, 5, 5, 7, 9)))),
    try_line("error", tryCatch(py_eval("1/0"), error = function(e) if (grepl("ZeroDivisionError", conditionMessage(e))) "raised" else conditionMessage(e)))
  )
}

ui <- fluidPage(
  titlePanel("reticulate in the browser"),
  p("Each line below came out of Python (Pyodide) running inside the webR worker."),
  verbatimTextOutput("state")
)

server <- function(input, output, session) {
  output$state <- renderText(paste(run_python(), collapse = "\n"))
}

shinyApp(ui, server)
