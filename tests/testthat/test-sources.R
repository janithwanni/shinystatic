test_that("classify_fn recognises the three ways a function can start an app", {
  skip_if_not(nzchar(system.file(package = "fixturepkg", lib.loc = project_lib())), "fixturepkg not installed; run a build first")
  expect_equal(classify_fn("fixturepkg::run_app()", "fixturepkg")$kind, "returns_app")
  demo <- classify_fn("fixturepkg::run_demo()", "fixturepkg")
  expect_equal(demo$kind, "app_dir")
  expect_true(file.exists(file.path(demo$app_dir, "app.R")))
  expect_equal(classify_fn("fixturepkg::run_gadget()", "fixturepkg")$kind, "captured_object")
  expect_equal(classify_fn("fixturepkg::pretty_number(1)", "fixturepkg")$kind, "unknown")
})

test_that("classify_fn records the folder of a shinyAppDir() app, and it is staged when webR lacks it", {
  skip_if_not(nzchar(system.file(package = "shiny", lib.loc = project_lib())), "shiny not installed in the build library")
  call <- 'shiny::shinyAppDir(system.file("examples/01_hello", package = "shiny"))'
  cls <- classify_fn(call, "shiny")
  expect_equal(cls$kind, "returns_app")
  expect_true(file.exists(file.path(cls$app_dir, "app.R")))
  # shiny is built into webR, without examples/.
  expect_match(app_dir_unavailable(cls$app_dir, "shiny", builtin = "shiny"), "built-in copy")
  # The same folder from a package installed from a full binary is found in the browser.
  expect_null(app_dir_unavailable(cls$app_dir, "shiny", builtin = character()))
  # A folder outside the package never exists in the browser.
  expect_match(app_dir_unavailable(tempdir(), "shiny", builtin = character()), "not part of")
  # shinyApp() objects have no folder.
  expect_null(classify_fn("shiny::shinyApp('x', function(input, output) NULL)", "shiny")$app_dir)

  # builtin is given because shinylive will not locate its assets during tests.
  dest <- tempfile("stage-")
  info <- stage_function(list(call = call, package = list(cran = "shiny")), dest, "t", builtin = "shiny")
  expect_equal(info$classified_as, "app_dir")
  expect_true(file.exists(file.path(dest, "app.R")))
  expect_false(any(grepl("system.file", readLines(file.path(dest, "app.R")))))
})

test_that("the capture shim turns a runGadget() call into an app object", {
  skip_if_not(nzchar(system.file(package = "fixturepkg", lib.loc = project_lib())), "fixturepkg not installed")
  dir <- tempfile(); dir.create(dir)
  writeLines(capture_shim_app("fixturepkg::run_gadget()", "fixturepkg"), file.path(dir, "app.R"))
  original <- get("runGadget", envir = asNamespace("shiny"))
  # Like shiny::shinyAppDir(): evaluate app.R and use its last value.
  value <- eval(parse(file.path(dir, "app.R")), envir = new.env(parent = globalenv()))
  expect_s3_class(value, "shiny.appobj")
  # The real runGadget is put back afterwards.
  expect_identical(get("runGadget", envir = asNamespace("shiny")), original)
})

test_that("local_build_info accepts pure-R packages and rejects compiled ones", {
  skip_if_not(nzchar(system.file(package = "fixturepkg", lib.loc = project_lib())), "fixturepkg not installed")
  ok <- local_build_info("fixturepkg", list(r_minor = paste(R.version$major, sub("\\..*$", "", R.version$minor), sep = ".")))
  expect_true(ok$ok)
  expect_equal(ok$deps, "shiny")
  local_mocked_bindings(universe_build = function(...) list(ok = FALSE, why = "R-universe has no WebAssembly build of it"))
  compiled <- local_build_info("jsonlite", list(r_minor = "4.6"))
  expect_false(compiled$ok)
  expect_match(compiled$why, "compiled code")
  expect_false(local_build_info("no.such.package", list(r_minor = "4.6"))$ok)
})

test_that("hint blocks are added once and replaced on re-runs", {
  dir <- tempfile(); dir.create(dir)
  writeLines("shinyApp(ui, server)", file.path(dir, "app.R"))
  add_hint_block(dir, c("plotly", "DT"))
  add_hint_block(dir, "plotly")
  lines <- readLines(file.path(dir, "app.R"))
  expect_equal(sum(grepl("shiny-gallery: packages loaded indirectly", lines)), 1)
  expect_true(any(grepl("library(plotly)", lines, fixed = TRUE)))
  expect_false(any(grepl("library(DT)", lines, fixed = TRUE)))
  # The app object must stay app.R's last value, or shinyAppDir() refuses the file.
  expect_equal(tail(lines, 1), "shinyApp(ui, server)")
  # A block an older build left at the end is moved to the top.
  writeLines(c("shinyApp(ui, server)", "", HINT_MARKER, "# (old)", "if (FALSE) {", "  library(DT)", "}"), file.path(dir, "app.R"))
  add_hint_block(dir, "maps")
  lines <- readLines(file.path(dir, "app.R"))
  expect_equal(lines[1], HINT_MARKER)
  expect_equal(tail(lines, 1), "shinyApp(ui, server)")
  expect_false(any(grepl("library(DT)", lines, fixed = TRUE)))
  value <- withVisible(eval(parse(text = sub("shinyApp\\(ui, server\\)", "'app'", lines))))
  expect_equal(value$value, "app")
})

test_that("staging never copies secrets and honours .gitignore and files: globs", {
  skip_if(Sys.which("git") == "", "git not available")
  src <- tempfile("app-")
  dir.create(file.path(src, "data"), recursive = TRUE)
  dir.create(file.path(src, "cache"))
  dir.create(file.path(src, "data-raw"))
  writeLines("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", file.path(src, "app.R"))
  writeLines("API_KEY=secret", file.path(src, ".Renviron"))
  writeLines("x", file.path(src, ".RData"))
  saveRDS(1, file.path(src, "data", "a.rds"))
  writeLines("big", file.path(src, "cache", "tile.tif"))
  writeLines("raw", file.path(src, "data-raw", "build.R"))
  writeLines("cache/", file.path(src, ".gitignore"))
  run_git(c("-C", src, "init", "--quiet"))
  # Even a committed .Renviron must not be shipped.
  run_git(c("-C", src, "add", "-f", ".Renviron", "app.R"))

  dest <- tempfile("stage-")
  res <- copy_app_dir(src, dest, files = list(exclude = list("data-raw/**")))
  shipped <- list.files(dest, recursive = TRUE, all.files = TRUE)
  expect_true(res$git)
  expect_setequal(shipped, c("app.R", ".gitignore", "data/a.rds"))
  expect_equal(res$secrets_skipped, ".Renviron")
  expect_equal(res$excluded, "data-raw/build.R")

  # Outside git every file is a candidate, but secrets still stay out.
  unlink(file.path(src, ".git"), recursive = TRUE)
  res <- copy_app_dir(src, dest, files = list(include = list("data/*.rds")))
  expect_false(res$git)
  expect_setequal(list.files(dest, recursive = TRUE, all.files = TRUE), c("app.R", "data/a.rds"))
})

test_that("gallery.yml globs: * stays in a folder, ** crosses folders", {
  p <- c("data/a.rds", "data/melbourne/homes.rds", "R/x.R", "app.R")
  expect_equal(glob_match(p, list("data/*.rds")), c(TRUE, FALSE, FALSE, FALSE))
  expect_equal(glob_match(p, list("data/**")), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(glob_match(p, list("**/*.rds")), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(glob_match(p, list("data")), c(TRUE, TRUE, FALSE, FALSE))
  expect_equal(glob_match(p, list()), rep(FALSE, 4))
})

test_that("relative local:: refs in install: resolve against the app's folder", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "apps", "one"), recursive = TRUE); dir.create(file.path(root, "pkgs", "x"), recursive = TRUE)
  withr::local_options(shinystatic.base = file.path(root, "apps", "one"))
  expect_equal(resolve_install_refs(c("local::../../pkgs/x", "local::~/R/y", "owner/z", "local::/abs/w")),
               c(paste0("local::", normalizePath(file.path(root, "pkgs", "x"))), "local::~/R/y", "owner/z", "local::/abs/w"))
  expect_equal(resolve_install_refs(NULL), character())
})
