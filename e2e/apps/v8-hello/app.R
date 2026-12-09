# V8 in the browser: the common calls an app makes on a JavaScript context.
# Each line of output is "name: ok: value" or "name: error: message", so a probe
# can read the result without knowing the app.

library(shiny)
library(V8)

try_line <- function(name, expr) {
  v <- tryCatch(paste(format(expr), collapse = " "), error = function(e) paste("error:", conditionMessage(e)))
  if (!startsWith(v, "error:")) v <- paste("ok:", v)
  sprintf("%s: %s", name, v)
}

run_v8 <- function() {
  ct <- v8()
  c(
    try_line("eval", ct$eval("1 + 2")),
    try_line("assign-get", { ct$assign("xs", c(1.5, 2.5, 4)); ct$get("xs.map(function (x) { return x * 2; })") }),
    try_line("call", { ct$eval("function greet(n) { return 'hi ' + n; }"); ct$call("greet", "R") }),
    try_line("json", { ct$assign("df", data.frame(a = 1:2, b = c("x", "y"))); ct$get("df[1].b") }),
    try_line("JS", ct$get(JS("[1, 2, 3].reduce(function (a, b) { return a + b; })"))),
    # A second context works (in the browser it shares the first one's globals,
    # see runtimes/js/README.md).
    try_line("contexts", suppressWarnings({ other <- v8(); other$eval("6 * 7") })),
    try_line("validate", c(ct$validate("var f = function (x) { return x; }"), ct$validate("function (")))
  )
}

ui <- fluidPage(
  titlePanel("V8 in the browser"),
  p("Each line below came out of a JavaScript context created with V8::v8()."),
  verbatimTextOutput("state")
)

server <- function(input, output, session) {
  output$state <- renderText(paste(run_v8(), collapse = "\n"))
}

shinyApp(ui, server)
