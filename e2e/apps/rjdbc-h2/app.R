# RJDBC with H2 (a database written in Java), in memory: DBI calls through
# RJDBC, rJava and the JVM in the page. RJDBC's own jar comes from its java/
# folder; h2.jar is found in this file.
library(shiny)
library(DBI)
library(RJDBC)
source("check.R")

drv <- JDBC("org.h2.Driver", "java/h2.jar", identifier.quote = "\"")
con <- dbConnect(drv, "jdbc:h2:mem:e2e;DB_CLOSE_DELAY=-1", "sa", "")

run_checks <- function() {
  cars <- data.frame(model = rownames(mtcars)[1:5], mpg = mtcars$mpg[1:5], cyl = as.integer(mtcars$cyl[1:5]))
  c(
    check("write-table", { dbWriteTable(con, "CARS", cars, overwrite = TRUE); "written" }, "written"),
    check("list-tables", "CARS" %in% dbListTables(con), TRUE),
    # COUNT(*) is a BIGINT, which RJDBC returns as text (it may not fit a double).
    check("count", dbGetQuery(con, "SELECT COUNT(*) AS N FROM CARS")$N, "5"),
    check("aggregate", dbGetQuery(con, "SELECT CYL, AVG(MPG) AS M FROM CARS GROUP BY CYL ORDER BY CYL")$M,
          as.vector(tapply(cars$mpg, cars$cyl, mean))),
    check("read-table", { d <- dbReadTable(con, "CARS"); d$MODEL[order(d$MPG)][1] }, cars$model[which.min(cars$mpg)]),
    check("update", { dbSendUpdate(con, "UPDATE CARS SET MPG = MPG + 1 WHERE CYL = 4"); dbGetQuery(con, "SELECT MAX(MPG) AS X FROM CARS")$X },
          max(cars$mpg + (cars$cyl == 4))),
    check("prepared", dbGetQuery(con, "SELECT MODEL FROM CARS WHERE CYL = ? ORDER BY MODEL", list(6L))$MODEL,
          sort(cars$model[cars$cyl == 6])),
    check("sql-error", tryCatch(dbGetQuery(con, "SELECT * FROM NOPE"), error = function(e) "raised"), "raised"),
    check("columns", dbListFields(con, "CARS"), c("MODEL", "MPG", "CYL"))
  )
}

ui <- fluidPage(titlePanel("RJDBC + H2"), verbatimTextOutput("state"))
server <- function(input, output, session) output$state <- renderText(paste(run_checks(), collapse = "\n"))
shinyApp(ui, server)
