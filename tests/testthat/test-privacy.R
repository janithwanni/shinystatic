test_that("public paths are relative inside the project and folder names outside it", {
  root <- normalizePath(ss_base())
  expect_equal(public_path(file.path(root, "fixtures", "basic")), "fixtures/basic")
  expect_equal(public_path(file.path(home_dir(), "R_projects", "myapp")), "myapp")
  expect_equal(public_path("fixtures/basic"), "fixtures/basic")
})

test_that("public_source removes local paths from app and package sources", {
  root <- normalizePath(ss_base())
  src <- public_source(list(type = "local", path = file.path(root, "fixtures", "basic")))
  expect_equal(src$path, "fixtures/basic")
  src <- public_source(list(type = "function", call = "x::run()",
                            package = list(name = "x", ref = paste0("local::", file.path(home_dir(), "R", "x")), kind = "local")))
  expect_equal(src$package$ref, "local::x")
  expect_false(grepl(home_dir(), paste(unlist(src), collapse = " "), fixed = TRUE))
})

test_that("a shipped package copy has no local paths or user name, and still loads", {
  installed <- system.file(package = "fixturepkg", lib.loc = project_lib())
  skip_if(!nzchar(installed), "fixturepkg is not installed in the project library")
  lib <- tempfile("lib-")
  dir.create(lib)
  file.copy(installed, lib, recursive = TRUE)
  scrub_package_dir(file.path(lib, "fixturepkg"))

  expect_length(private_hits_in_package(file.path(lib, "fixturepkg")), 0)
  desc <- read.dcf(file.path(lib, "fixturepkg", "DESCRIPTION"))
  expect_false("RemotePkgRef" %in% colnames(desc) && grepl(home_dir(), desc[1, "RemotePkgRef"], fixed = TRUE))
  expect_false(grepl(";", desc[1, "Packaged"]))
  meta <- readRDS(file.path(lib, "fixturepkg", "Meta", "package.rds"))
  expect_false(any(grepl(home_dir(), meta$DESCRIPTION, fixed = TRUE)))

  out <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(sprintf(
    ".libPaths(c('%s', '%s', .Library)); library(fixturepkg); cat(class(fixturepkg::run_app())[1])", lib, project_lib()))),
    stdout = TRUE, stderr = TRUE)
  expect_equal(tail(out, 1), "shiny.appobj")
})

test_that("the site check catches a home path in any public text file", {
  site <- tempfile("site-")
  dir.create(file.path(site, "apps", "x"), recursive = TRUE)
  writeLines('{"ok": true}', file.path(site, "gallery.json"))
  expect_true(check_public_privacy(site))
  writeLines(sprintf('{"path": "%s/data.csv"}', home_dir()), file.path(site, "apps", "x", "app.json"))
  expect_error(check_public_privacy(site), "apps/x/app.json")
})

test_that("Windows paths are made public and scrubbed too", {
  withr::local_options(shinystatic.base = "C:/Users/me/proj")
  local_mocked_bindings(home_dir = function() "C:/Users/me/Documents")
  expect_equal(public_path("C:\\Users\\me\\proj\\fixtures\\basic"), "fixtures/basic")
  expect_equal(public_path("C:\\Users\\me\\Documents/R_projects/myapp"), "myapp")
  expect_equal(public_path("D:/data/app"), "app")
  expect_equal(scrub_strings("at C:\\Users\\me\\Documents\\R\\x and C:/Users/me/Documents/y"), "at ~\\R\\x and ~/y")
  expect_true("C:\\\\Users\\\\me\\\\Documents" %in% home_needles())
})
