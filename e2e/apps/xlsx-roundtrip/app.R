# xlsx (Apache POI on the JVM in the page): write a workbook to a file in R's
# file system and read it back, plus cell styles and formulas.
library(shiny)
library(xlsx)
library(rJava)
source("check.R")

run_checks <- function() {
  f <- tempfile(fileext = ".xlsx")
  df <- data.frame(name = c("a", "b", "c"), value = c(1.5, 2.5, 4), n = 1:3)
  c(
    check("write", { write.xlsx(df, f, sheetName = "data", row.names = FALSE); file.exists(f) && file.size(f) > 0 }, TRUE),
    check("read", read.xlsx(f, sheetName = "data"), df),
    check("read2", read.xlsx2(f, sheetIndex = 1, colClasses = c("character", "numeric", "integer")), df),
    check("workbook", {
      wb <- createWorkbook()
      sh <- createSheet(wb, "calc")
      rows <- createRow(sh, 1:2)
      cells <- createCell(rows, colIndex = 1:2)
      setCellValue(cells[[1, 1]], 20)
      setCellValue(cells[[1, 2]], 22)
      .jcall(cells[[2, 1]], "V", "setCellFormula", "A1+B1")   # POI directly, through rJava
      cs <- CellStyle(wb) + Font(wb, isBold = TRUE)
      setCellStyle(cells[[1, 1]], cs)
      g <- tempfile(fileext = ".xlsx")
      saveWorkbook(wb, g)
      wb2 <- loadWorkbook(g)
      c(names(getSheets(wb2)), getCellValue(getCells(getRows(getSheets(wb2)[[1]]))[["1.2"]]))
    }, c("calc", "22")),
    check("sheets", names(getSheets(loadWorkbook(f))), "data")
  )
}

ui <- fluidPage(titlePanel("xlsx"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
