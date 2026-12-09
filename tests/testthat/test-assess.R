fake_db <- function() {
  m <- rbind(
    c(Package = "plotly", Version = "4.12.1", Depends = "R (>= 4.0), ggplot2", Imports = "httr, jsonlite"),
    c(Package = "ggplot2", Version = "4.0.3", Depends = NA, Imports = "rlang"),
    c(Package = "httr", Version = "1.4.7", Depends = NA, Imports = "curl, jsonlite"),
    c(Package = "curl", Version = "8.0.0", Depends = NA, Imports = NA),
    c(Package = "rlang", Version = "1.1.0", Depends = NA, Imports = NA),
    c(Package = "DBI", Version = "1.3.0", Depends = NA, Imports = NA)
  )
  rownames(m) <- m[, "Package"]
  m
}

test_that("resolve_closure follows Depends and Imports and traces missing packages", {
  cl <- resolve_closure(c("plotly", "RPostgres"), fake_db(), builtin = c("jsonlite", "shiny"))
  expect_setequal(names(cl), c("plotly", "RPostgres", "ggplot2", "httr", "jsonlite", "rlang", "curl"))
  expect_equal(cl$RPostgres$source, "missing")
  expect_equal(cl$jsonlite$source, "builtin")
  expect_equal(cl$curl$chain, c("plotly", "httr", "curl"))
  expect_equal(cl$curl$top_level, "plotly")
})

test_that("resolve_closure treats local builds as available and follows their deps", {
  local <- list(mypkg = list(version = "0.1.0", deps = c("DBI", "gone")))
  cl <- resolve_closure("mypkg", fake_db(), builtin = character(), local = local)
  expect_equal(cl$mypkg$source, "local-build")
  expect_equal(cl$DBI$source, "wasm-repo")
  expect_equal(cl$gone$source, "missing")
})

test_that("strip_r_comments keeps # inside strings", {
  expect_equal(strip_r_comments(c("x <- 1 # comment", "y <- '#not' # yes", "# all")),
               c("x <- 1 ", "y <- '#not' ", ""))
})

test_that("hazard patterns flag what they should and not what they should not", {
  pats <- read_hazards()$patterns
  dir <- tempfile(); dir.create(dir)
  writeLines(c(
    "f <- system.file('x', package = 'mypkg')",         # not system()
    "h <- system('hostname', intern = TRUE)",           # system()
    "con <- dbConnect(duckdb::duckdb())",               # in-browser db: fine
    "con2 <- dbConnect(RPostgres::Postgres(), host = 'db')",
    "q <- parseQueryString(session$clientData$url_search)",  # works: the build passes the query on
    "enableBookmarking('url')",
    "# system('commented out')",
    "r <- session$request"                              # not an HTTP call
  ), file.path(dir, "app.R"))
  ids <- vapply(scan_patterns(dir, pats), `[[`, character(1), "id")
  expect_true("system-call" %in% ids)
  expect_true("db-connect" %in% ids)
  expect_true("bookmarking" %in% ids)
  expect_false("http-call" %in% ids)
  hit <- Filter(function(h) h$id == "system-call", scan_patterns(dir, pats))[[1]]
  expect_equal(hit$where, "app.R:2")
  db <- Filter(function(h) h$id == "db-connect", scan_patterns(dir, pats))[[1]]
  expect_equal(db$where, "app.R:4")
})

test_that("HTTP calls are flagged, but session$request and other names are not", {
  pats <- Filter(function(p) p$id == "http-call", read_hazards()$patterns)
  dir <- tempfile(); dir.create(dir)
  writeLines(c("r <- session$request", "x <- my_request(1)"), file.path(dir, "a.R"))
  expect_length(scan_patterns(dir, pats), 0)
  writeLines(c("res <- httr::GET('https://api.example.com')", "req <- request('https://x.org')"), file.path(dir, "a.R"))
  expect_equal(scan_patterns(dir, pats)[[1]]$where, "a.R:1,2")
})

test_that("font_google() without local = FALSE is flagged, and the autofix fixes it", {
  hz <- read_hazards()
  p <- Filter(function(x) x$id == "google-fonts-download", hz$patterns)[[1]]
  expect_true(grepl(p$regex, 'bs_theme(base_font = font_google("Inter"))', perl = TRUE))
  expect_true(grepl(p$regex, 'font_google("Inter", wght = 400)', perl = TRUE))
  expect_true(grepl(p$regex, 'font_google("Inter", wght = c(400, 700))', perl = TRUE))
  expect_false(grepl(p$regex, 'font_google("Inter", local = FALSE)', perl = TRUE))
  expect_false(grepl(p$regex, 'font_google("Inter", wght = c(400, 700), local = FALSE)', perl = TRUE))

  stage <- tempfile("stage-")
  dir.create(stage)
  writeLines(c('theme <- bslib::bs_theme(base_font = font_google("Inter"), code_font = font_google("Fira Code", wght = 400))',
               'h <- font_google("Lato", wght = c(400, 700))',
               'k <- font_google("Roboto", local = TRUE)',
               'x <- 1'), file.path(stage, "app.R"))
  expect_equal(fix_google_fonts(stage), 2L)
  x <- readLines(file.path(stage, "app.R"))
  expect_equal(x[1], 'theme <- bslib::bs_theme(base_font = font_google("Inter", local = FALSE), code_font = font_google("Fira Code", wght = 400, local = FALSE))')
  expect_equal(x[2], 'h <- font_google("Lato", wght = c(400, 700), local = FALSE)')
  expect_equal(x[3], 'k <- font_google("Roboto", local = TRUE)')  # an explicit choice is left alone
  expect_false(any(grepl(p$regex, x[1:2], perl = TRUE)))
  expect_silent(parse(text = x))
})

test_that("autofixes add the shim prelude once and turn fixed patterns into notes", {
  stage <- tempfile("stage-")
  dir.create(stage)
  writeLines(c("library(shiny)", "library(future)",
               "plan(multisession, workers = 4)",
               "r <- parallel::mclapply(1:3, sqrt, mc.cores = 2)",
               "j <- parallel::mcparallel(1)",
               "shinyApp(fluidPage(), function(input, output) {})"), file.path(stage, "app.R"))
  fixed <- apply_autofixes(stage)
  expect_setequal(names(fixed), c("parallel-fork", "future-plan"))
  x <- readLines(file.path(stage, "app.R"))
  expect_true(startsWith(x[1], AUTOFIX_MARKER))
  expect_silent(parse(text = x))
  add_shim_prelude(stage, "parallel-fork")  # a second run must not add it again
  expect_equal(sum(startsWith(readLines(file.path(stage, "app.R")), AUTOFIX_MARKER)), 1L)
  # The prelude itself must not trip the patterns, or add packages.
  pre <- shim_prelude(c("parallel-fork", "future-plan"))
  for (pat in read_hazards()$patterns) expect_false(any(grepl(pat$regex, strip_r_comments(pre), perl = TRUE)), info = pat$id)
  expect_false(any(c("future", "parallel") %in% app_packages({
    d <- tempfile(); dir.create(d); writeLines(pre, file.path(d, "app.R")); d
  })))

  a <- assess_app(list(id = "t"), list(stage = stage, autofix = fixed), db = fake_db(), builtin = c("shiny", "future", "parallel"))
  ids <- vapply(a$problems, `[[`, "", "id")
  expect_false("code:fork" %in% ids)
  expect_false("code:future-plan" %in% ids)
  expect_true("code:fork-process" %in% ids)  # mcparallel() is not covered by the shim
  expect_true(all(c("autofix:parallel-fork", "autofix:future-plan") %in% ids))
})

test_that("the shim prelude does nothing natively", {
  env <- new.env()
  expect_silent(eval(parse(text = shim_prelude(c("parallel-fork", "future-plan"))), env))
  expect_identical(parallel::mclapply, get("mclapply", envir = asNamespace("parallel")))
  expect_null(getOption("mc.cores"))
})
