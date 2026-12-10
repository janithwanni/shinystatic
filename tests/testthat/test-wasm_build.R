test_that("prepare_source drops git data and native build leftovers", {
  src <- tempfile("pkgsrc-")
  dir.create(file.path(src, "src"), recursive = TRUE)
  dir.create(file.path(src, ".git"))
  dir.create(file.path(src, "R"))
  writeLines("Package: p", file.path(src, "DESCRIPTION"))
  writeLines("f <- 1", file.path(src, "R", "f.R"))
  writeLines("int x;", file.path(src, "src", "a.c"))
  for (f in c("a.o", "p.so", "p.dll", "p.dylib")) writeLines("native", file.path(src, "src", f))
  writeLines("ref", file.path(src, ".git", "HEAD"))
  dest <- tempfile("prep-")
  out <- prepare_source(list(kind = "local", path = src), "p", dest)
  expect_setequal(list.files(out, recursive = TRUE, all.files = TRUE), c("DESCRIPTION", "R/f.R", "src/a.c"))
})

test_that("source_key changes with content and ignores leftovers via prepare_source", {
  src <- tempfile("pkgsrc-")
  dir.create(file.path(src, "src"), recursive = TRUE)
  writeLines("int x;", file.path(src, "src", "a.c"))
  key <- function() source_key(prepare_source(list(kind = "local", path = src), "p", tempfile()))
  k1 <- key()
  writeLines("native", file.path(src, "src", "a.o"))
  expect_equal(key(), k1)          # a build leftover does not count
  writeLines("int y;", file.path(src, "src", "a.c"))
  expect_false(identical(key(), k1)) # a source change does
})

test_that("package_source reads what pak recorded", {
  skip_if_not(nzchar(system.file(package = "fixturepkg", lib.loc = project_lib())), "fixturepkg not installed")
  s <- package_source("fixturepkg")
  expect_equal(s$kind, "local")
  expect_true(file.exists(file.path(s$path, "DESCRIPTION")))
  expect_equal(package_source("no.such.pkg")$kind, "unknown")
})

test_that("assess does not build without the build option, and says how to", {
  skip_if_not(nzchar(system.file(package = "jsonlite", lib.loc = project_lib())), "jsonlite not installed")
  withr::local_options(shinystatic.wasm_build = FALSE)
  local_mocked_bindings(universe_build = function(...) list(ok = FALSE, why = "R-universe has no WebAssembly build of it"))
  info <- local_build_info("jsonlite", list(r_minor = "4.6", wasm_build = list(image = "ghcr.io/r-wasm/webr:v0.6.0")))
  expect_false(info$ok)
  expect_match(info$why, "compiled code")
})

test_that("pure-R packages installed under any R 4.x ship; newer than webR is flagged", {
  expect_true(r_version_fit("4.6", "4.6")$ok)
  expect_null(r_version_fit("4.6", "4.6")$note)
  old <- r_version_fit("4.1", "4.6")
  expect_true(old$ok)
  expect_false(old$newer)
  expect_match(old$note, "R 4.1")
  new <- r_version_fit("4.7", "4.6")
  expect_true(new$ok)
  expect_true(new$newer)
  expect_false(r_version_fit("3.6", "4.6")$ok)
  expect_false(r_version_fit("", "4.6")$ok)
})
