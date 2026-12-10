test_that("packages only a DESCRIPTION lists are kept apart, unless the app uses load_all()", {
  stage <- withr::local_tempdir()
  writeLines(c("library(shiny)", "jsonlite::toJSON(1)"), file.path(stage, "app.R"))
  writeLines(c("Package: myapp", "Title: An app", "Version: 0.1",
               "Imports: shiny, jsonlite, arrow (>= 10.0), pkgload"), file.path(stage, "DESCRIPTION"))
  pkgs <- app_packages(stage)
  expect_true(all(c("shiny", "jsonlite", "arrow", "pkgload") %in% pkgs))
  expect_setequal(attr(pkgs, "description_only"), c("arrow", "pkgload"))

  writeLines(c("pkgload::load_all()", "library(shiny)"), file.path(stage, "app.R"))
  expect_length(attr(app_packages(stage), "description_only"), 0)
})

test_that("strip_description_packages() removes only the named entries", {
  stage <- withr::local_tempdir()
  writeLines(c("Package: myapp", "Title: An app", "Version: 0.1",
               "Depends: R (>= 4.1)",
               "Imports:", "    shiny,", "    arrow (>= 10.0),", "    jsonlite",
               "LinkingTo: arrow"), file.path(stage, "DESCRIPTION"))
  expect_setequal(strip_description_packages(stage, list("arrow")), "arrow")
  d <- read.dcf(file.path(stage, "DESCRIPTION"))
  expect_equal(unname(d[1, "Package"]), "myapp")
  expect_match(d[1, "Depends"], "R (>= 4.1)", fixed = TRUE)
  expect_match(d[1, "Imports"], "shiny")
  expect_match(d[1, "Imports"], "jsonlite")
  expect_no_match(d[1, "Imports"], "arrow")
  expect_false("LinkingTo" %in% colnames(d))
  expect_length(strip_description_packages(stage, character()), 0)
  expect_length(strip_description_packages(withr::local_tempdir(), "arrow"), 0)
})
