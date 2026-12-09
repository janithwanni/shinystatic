test_that("required_by_message finds packages in R's usual messages", {
  expect_equal(required_by_message(c(
    "Warning: Error in map_data: The package \"maps\" is required for `map_data()`.",
    "! The packages \"a.b\", \"cc\" and \"d2\" are required.",
    "Error in loadNamespace(x) : there is no package called ‘quantreg’",
    "Package \"readODS\" needed for this function to work. Please install it.",
    "nothing here about heatmaps"
  )), c("maps", "a.b", "cc", "d2", "quantreg", "readODS"))
  expect_length(required_by_message(character()), 0)
})

test_that("names_package matches whole package names only", {
  expect_true(names_package("maps", "The package \"maps\" is required"))
  expect_false(names_package("maps", "heatmaps failed"))
  expect_false(names_package("sf", "sfheaders: error"))
  expect_true(names_package("data.table", "no data.table here"))
})

test_that("the trace runner parses and hides what it is told to", {
  r <- trace_runner("/stage", "/out", hide = c("tibble", "maps"))
  expect_silent(parse(text = r))
  expect_true(any(grepl('c("tibble", "maps")', r, fixed = TRUE)))
})

test_that("sort_needed drops what another hint pulls in, and splits by availability", {
  db <- rbind(
    c(Package = "mgcv", Version = "1.9", Depends = "nlme", Imports = "Matrix"),
    c(Package = "nlme", Version = "3.1", Depends = NA, Imports = NA),
    c(Package = "Matrix", Version = "1.7", Depends = NA, Imports = NA)
  )
  rownames(db) <- db[, "Package"]
  hz <- list(packages = list(callr = list(severity = "block")))
  s <- sort_needed(c("mgcv", "nlme", "nowasm", "callr"), db, builtin = character(), hazards = hz)
  expect_equal(s$hints, "mgcv")
  expect_equal(s$no_wasm, "nowasm")
  expect_equal(s$blocked, "callr")
})

test_that("trace_candidates drops bundled, built-in and ignored packages", {
  hz <- list(trace_ignore = list(ragg = list(reason = "x")))
  expect_equal(trace_candidates(c("ragg", "shiny", "stats", "mgcv", "ggplot2"), bundled = "ggplot2", builtin = "shiny", hazards = hz),
               "mgcv")
})
