# Served files: data/ is not in app.json; R downloads each file when it first
# reads it, through the browser (HEAD, then GET, by range for a large file).
library(shiny)
source("check.R")

# blob.bin holds byte i %% 251 at offset i (0-based), 3 MiB of it.
blob_at <- function(offset, n = 4L) {
  con <- file("data/blob.bin", "rb")
  on.exit(close(con))
  seek(con, offset)
  as.integer(readBin(con, "raw", n))
}

run_checks <- function() c(
  check("csv-rows", nrow(read.csv("data/values.csv")), 500L),
  check("csv-sum", round(sum(read.csv("data/values.csv")$value), 3), round(sum(round(sin(1:500) * 100, 3)), 3)),
  check("blob-size", file.size("data/blob.bin"), 3 * 1024^2),
  check("blob-start", blob_at(0), 0:3),
  check("blob-middle", blob_at(1572864), (1572864 + 0:3) %% 251),
  check("blob-end", blob_at(3 * 1024^2 - 4), (3 * 1024^2 - 4 + 0:3) %% 251)
)

ui <- fluidPage(titlePanel("Served files"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
