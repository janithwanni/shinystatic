# rJava in the browser, written as for the desktop.
#
# The JVM (CheerpJ) runs in its own worker in the page, and every call below is
# synchronous: the rJava shim blocks the webR worker on one request per call,
# which the page's service worker answers from the JVM. No polling, no changes
# for the browser; only the build config says which runtime to use.

library(shiny)
library(rJava)

.jinit()
.jaddClassPath("java/greeter.jar")   # the build serves this jar and puts it on the class path

check <- function(name, expr) {
  tryCatch(sprintf("%s: ok: %s", name, paste(format(expr), collapse = " ")),
           error = function(e) sprintf("%s: error: %s", name, conditionMessage(e)))
}

ui <- fluidPage(
  titlePanel("rJava in the browser"),
  p("Each value below came out of a JVM running in this page."),
  verbatimTextOutput("state")
)

server <- function(input, output, session) {
  output$state <- renderText({
    paste(c(
      check("text", {
        sb <- .jnew("java/lang/StringBuilder", "ok: ")
        sb$append("hi")
        sb$toString()
      }),
      check("max", .jcall("java/lang/Math", "D", "max", 3.5, 7.25)),
      check("greeter", .jcall(.jnew("hello.Greeter", "R"), "S", "greet")),
      check("array", paste(.jcall("hello.Greeter", "[D", "squares", c(1, 2, 3)), collapse = ",")),
      check("exception", tryCatch(J("java.lang.Integer")$parseInt("x"),
                                  NumberFormatException = function(e) "caught NumberFormatException"))
    ), collapse = "\n")
  })
}

shinyApp(ui, server)
