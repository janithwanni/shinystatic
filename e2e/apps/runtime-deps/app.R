# An HTML dependency sent in a custom message, as leaflet::leafletProxy() sends
# the marker-cluster plugin: the handler renders it with Shiny's synchronous
# renderDependencies() and uses it at once. Under shinylive that render's
# synchronous XHR bypasses the service worker and 404s, unless shinystatic
# renders the message's dependencies first (start.js).
library(shiny)
source("check.R")

dep <- htmltools::htmlDependency("e2e-runtime-dep", "1.0.0", src = c(file = normalizePath("dep")), script = "dep.js")

ui <- fluidPage(
  titlePanel("Runtime dependencies"),
  tags$script(HTML("
    Shiny.addCustomMessageHandler('needs-dep', function(msg) {
      Shiny.renderDependencies(msg.dependencies);
      Shiny.setInputValue('dep_value', window.e2eDepValue || 'missing');
    });
  ")),
  verbatimTextOutput("state")
)

server <- function(input, output, session) {
  session$onFlushed(function() {
    session$sendCustomMessage("needs-dep", list(dependencies = list(createWebDependency(dep))))
  })
  output$state <- renderText({
    req(input$dep_value)
    check("runtime-dependency", input$dep_value, "loaded")
  })
}
shinyApp(ui, server)
