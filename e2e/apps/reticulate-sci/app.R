# reticulate on Pyodide: scientific packages, conversions both ways, Python
# classes, iterators, and files shared between R and Python.
library(shiny)
library(reticulate)
source("check.R")

np <- import("numpy")
pd <- import("pandas")
sk <- import("sklearn.linear_model")
stats <- import("scipy.stats")
plt <- import("matplotlib.pyplot")
source_python("helpers.py")

run_checks <- function() {
  c(
    check("sklearn", {
      m <- sk$LinearRegression()
      m$fit(r_to_py(mtcars["wt"]), mtcars$mpg)
      round(as.numeric(m$coef_), 4)
    }, round(unname(coef(lm(mpg ~ wt, mtcars))[2]), 4)),
    check("scipy", round(stats$norm$cdf(1.96), 6), 0.975002),
    check("matrix", py_to_r(r_to_py(matrix(c(1, 2, 3, 4, 5, 6), 2))), matrix(c(1, 2, 3, 4, 5, 6), 2)),
    check("shape", dim(np$zeros(c(2L, 3L))), c(2L, 3L)),
    check("dict", py_eval("{'a': 1, 'b': 'x'}"), list(a = 1L, b = "x")),
    check("none", is.null(py_eval("None")), TRUE),
    check("na", is.na(py_to_r(r_to_py(c(1, NA, 3))))[2], TRUE),
    check("data-frame", {
      df <- py_to_r(pd$DataFrame(list(x = c(1, 2), y = c("a", "b"))))
      c(nrow(df), class(df$y))
    }, c("2", "character")),
    check("factor", levels(py_to_r(r_to_py(data.frame(f = factor(c("lo", "hi", "lo")))))$f), c("hi", "lo")),
    check("class", { a <- Acc(); a$add(2L); a$add(3L) }, 5L),
    check("iterate", unlist(iterate(py_eval("iter(range(3))", convert = FALSE))), 0:2),
    check("builtins", import_builtins()$len(list(1, 2, 3)), 3L),
    check("py-var", { py$x <- 10; py_eval("x * 2") }, 20),
    check("error", tryCatch(py_eval("1/0"), error = function(e) grepl("ZeroDivisionError", conditionMessage(e))), TRUE),
    check("file-r-to-python", {
      write.csv(data.frame(v = c(1.5, 2.5)), "values.csv", row.names = FALSE)
      csv_total("values.csv", "v")
    }, 4),
    check("pandas-reads-r-file", { f <- tempfile(fileext = ".csv"); write.csv(mtcars[1:4, 1:2], f, row.names = FALSE); nrow(pd$read_csv(f)) }, 4L),
    check("file-python-to-r", {
      plt$figure()
      plt$plot(c(1, 2, 3), c(1, 4, 9))
      plt$savefig("plot.png")
      plt$close("all")
      file.exists("plot.png") && file.size("plot.png") > 1000
    }, TRUE)
  )
}

ui <- fluidPage(titlePanel("reticulate on Pyodide"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
