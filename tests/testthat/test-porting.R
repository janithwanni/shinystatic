test_that("a prebuild script gets STAGE_DIR on every platform", {
  # system2(env =) only works on Unix-alikes; this runs on the Windows CI too.
  dest <- withr::local_tempdir()
  script <- withr::local_tempfile(fileext = ".R")
  writeLines('writeLines(Sys.getenv("STAGE_DIR"), file.path(Sys.getenv("STAGE_DIR"), "seen.txt"))', script)
  run_prebuild(script, dest, "t")
  expect_equal(normalizePath(readLines(file.path(dest, "seen.txt"))), normalizePath(dest))

  writeLines('stop("broken on purpose")', script)
  expect_error(run_prebuild(script, dest, "t"), "prebuild failed")
})
