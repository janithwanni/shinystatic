library(shiny)
library(bslib)

ui <- page_sidebar(
  title = "Old Faithful waiting times",
  sidebar = sidebar(sliderInput("bins", "Number of bins", min = 5, max = 50, value = 30)),
  card(plotOutput("hist"))
)

server <- function(input, output, session) {
  output$hist <- renderPlot({
    x <- faithful$waiting
    hist(x, breaks = seq(min(x), max(x), length.out = input$bins + 1),
         col = "#4C78A8", border = "white", main = NULL,
         xlab = "Waiting time to next eruption (min)")
  })
}

shinyApp(ui, server)
