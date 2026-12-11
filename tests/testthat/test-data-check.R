test_that("R data that needs a package to load is found, and plain data is not", {
  dir <- withr::local_tempdir()
  plain <- file.path(dir, "plain.rds")
  saveRDS(data.frame(x = 1:3, y = letters[1:3]), plain)
  # A function's environment is its package's namespace: reading it loads jsonlite.
  fn <- file.path(dir, "fn.rds")
  saveRDS(jsonlite::toJSON, fn)
  rda <- file.path(dir, "both.rda")
  x <- 1:3
  f <- jsonlite::fromJSON
  save(x, f, file = rda)
  needs <- data_file_packages(c(plain, fn, rda, file.path(dir, "not-data.csv")))
  expect_setequal(names(needs), c(plain, fn, rda))
  expect_length(needs[[plain]], 0)
  expect_true("jsonlite" %in% needs[[fn]])
  expect_true("jsonlite" %in% needs[[rda]])

  files <- c("data/plain.rds" = plain, "data/fn.rds" = fn)
  expect_length(data_file_problems(files, available = c("base", "jsonlite")), 0)
  p <- data_file_problems(files, available = "base")
  expect_length(p, 1)
  expect_equal(p[[1]]$severity, "block")
  expect_equal(p[[1]]$id, "data:needs-package:data/fn.rds")
  expect_match(p[[1]]$reason, "data/fn.rds needs jsonlite", fixed = TRUE)
})

test_that("arrow's ALTREP columns are caught, and plain vectors are not", {
  skip_if_not_installed("arrow")
  # Looked up at run time rather than called with ::, which R CMD check would
  # require in Suggests: CI would then install arrow (large, and built from
  # source on some platforms) for this one test, which skips without it.
  write_parquet <- getExportedValue("arrow", "write_parquet")
  read_parquet <- getExportedValue("arrow", "read_parquet")
  dir <- withr::local_tempdir()
  pq <- file.path(dir, "x.parquet")
  write_parquet(data.frame(x = c(1.5, 2.5), s = c("a", "b")), pq)
  altrep <- file.path(dir, "altrep.rds")
  saveRDS(as.data.frame(read_parquet(pq)), altrep)
  plain <- file.path(dir, "plain.rds")
  withr::with_options(list(arrow.use_altrep = FALSE), saveRDS(as.data.frame(read_parquet(pq)), plain))
  needs <- data_file_packages(c(altrep, plain))
  expect_true("arrow" %in% needs[[altrep]])
  expect_false("arrow" %in% needs[[plain]])
  p <- data_file_problems(c("data/altrep.rds" = altrep), available = "base")
  expect_match(p[[1]]$detail, "arrow.use_altrep = FALSE", fixed = TRUE)
})
