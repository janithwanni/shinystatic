test_that("the served-files prelude is valid R and lists every file", {
  code <- served_prelude("my-app", c("data/a b.rds", "data/melbourne/homes.rds"))
  expect_silent(parse(text = code))
  txt <- paste(code, collapse = "\n")
  expect_match(txt, '"../../my-app/files/"', fixed = TRUE)
  expect_match(txt, '"data/a b.rds"', fixed = TRUE)
  # No literal webr:: (shinylive::export() would try to bundle the unrelated CRAN package).
  expect_false(grepl("webr::", txt, fixed = TRUE))
  # Natively it does nothing.
  env <- new.env()
  expect_silent(eval(parse(text = code), env))
})

test_that("served files leave the exported copy and the prelude goes first", {
  stage <- tempfile("stage-")
  dir.create(file.path(stage, "data", "melbourne"), recursive = TRUE)
  writeLines("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", file.path(stage, "app.R"))
  saveRDS(1, file.path(stage, "data", "melbourne", "homes.rds"))
  writeLines("a,b", file.path(stage, "data", "small.csv"))
  app <- list(id = "t-served", files = list(serve = list("data/**/*.rds")))
  out <- export_source_dir(app, stage)
  on.exit(unlink(out$dir, recursive = TRUE))
  expect_equal(out$served, "data/melbourne/homes.rds")
  expect_false(file.exists(file.path(out$dir, "data", "melbourne", "homes.rds")))
  expect_true(file.exists(file.path(out$dir, "data", "small.csv")))
  app_r <- readLines(file.path(out$dir, "app.R"))
  expect_true(startsWith(app_r[1], SERVED_MARKER))
  expect_equal(tail(app_r, 1), "shiny::shinyApp(shiny::fluidPage(), function(input, output) {})")
  # The stage itself is untouched.
  expect_true(file.exists(file.path(stage, "data", "melbourne", "homes.rds")))
  expect_length(readLines(file.path(stage, "app.R")), 1)
})

test_that("ui.R/server.R apps get the prelude in global.R", {
  stage <- tempfile("stage-")
  dir.create(file.path(stage, "data"), recursive = TRUE)
  writeLines("shiny::fluidPage()", file.path(stage, "ui.R"))
  writeLines("function(input, output) {}", file.path(stage, "server.R"))
  saveRDS(1, file.path(stage, "data", "x.rds"))
  out <- export_source_dir(list(id = "t-served2", files = list(serve = list("data/**"))), stage)
  on.exit(unlink(out$dir, recursive = TRUE))
  expect_true(startsWith(readLines(file.path(out$dir, "global.R"))[1], SERVED_MARKER))
  expect_false(file.exists(file.path(out$dir, "app.R")))
})

test_that("the lazy-file JavaScript returns a plain value, not the file node", {
  # Returning the node made eval_js() fail ("Can't construct data.frame") and
  # downloaded the file while converting it.
  txt <- paste(served_prelude("x", "data/a.rds"), collapse = "\n")
  expect_match(txt, "true, false); 0", fixed = TRUE)
})

test_that("files: mount: resolves globs and folders outside the stage", {
  src <- tempfile("src-")
  dir.create(file.path(src, "cache", "canopy"), recursive = TRUE)
  writeLines("vrt", file.path(src, "cache", "canopy", "mosaic.vrt"))
  writeLines("t1", file.path(src, "cache", "canopy", "14_1_1.tif"))
  writeLines("t2", file.path(src, "cache", "canopy", "14_2_2.tif"))
  writeLines("z", file.path(src, "cache", "canopy", "15_1_1.tif"))
  dir.create(file.path(src, "cache", "nested", "deep"), recursive = TRUE)
  writeLines("d", file.path(src, "cache", "nested", "deep", "x.rds"))

  m <- resolve_mounts(list(
    list(from = "cache/canopy/mosaic.vrt", to = "cache/canopy/"),
    list(from = "cache/canopy/14_*.tif", to = "cache/canopy/"),
    list(from = "cache/nested", to = "mnt/")
  ), src)

  # The trailing slash means "inside this folder"; paths never get a double slash.
  expect_setequal(m$to, c("cache/canopy/mosaic.vrt", "cache/canopy/14_1_1.tif",
                          "cache/canopy/14_2_2.tif", "mnt/deep/x.rds"))
  expect_false(any(grepl("//", m$to)))
  expect_true(all(file.exists(m$from)))
  expect_equal(sum(m$size), sum(file.size(m$from)))
  # Not in the stage, so nothing to lose by copying it later.
  expect_error(resolve_mounts(list(list(from = "cache/missing.tif")), src), "not found")
})

test_that("mounted files are exported under files/ and in the prelude", {
  stage <- tempfile("stage-")
  dir.create(stage)
  writeLines("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", file.path(stage, "app.R"))
  outside <- tempfile("outside-")
  dir.create(outside)
  writeLines("tile", file.path(outside, "14_1_1.tif"))
  staged <- list(stage = stage, mounts = resolve_mounts(list(list(from = file.path(outside, "14_1_1.tif"),
                                                               to = "cache/canopy/")), NULL))
  app <- list(id = "t-mount", files = NULL)
  out <- export_source_dir(app, staged)
  on.exit(unlink(out$dir, recursive = TRUE))
  expect_equal(out$served, "cache/canopy/14_1_1.tif")
  expect_match(paste(readLines(file.path(out$dir, "app.R")), collapse = "\n"),
               "cache/canopy/14_1_1.tif", fixed = TRUE)
  # The stage has no such file, so copy_served_files() must take it from the mount.
  dest <- tempfile("dest-")
  dir.create(dest)
  copy_served_files(staged, out$served, dest)
  expect_true(file.exists(file.path(dest, "files", "cache", "canopy", "14_1_1.tif")))
})

test_that("a served file over the per-file limit ships as parts behind one lazy file", {
  stage <- tempfile("stage-")
  dir.create(file.path(stage, "data"), recursive = TRUE)
  writeLines("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", file.path(stage, "app.R"))
  big <- as.raw(sample(0:255, 2.5 * 1024^2, replace = TRUE))
  writeBin(big, file.path(stage, "data", "big.bin"))
  saveRDS(1, file.path(stage, "data", "small.rds"))
  app <- list(id = "t-split", files = list(serve = list("data/**")))
  cfg <- list(limits = list(max_file_mib = 1))   # 1 MiB limit -> 1 MiB parts (floor of 0.8, min 1)
  out <- export_source_dir(app, stage, cfg)
  on.exit(unlink(out$dir, recursive = TRUE))
  expect_equal(out$split$path, "data/big.bin")
  expect_equal(out$split$n, 3L)

  # The prelude parses, lists the big file once (as a split file), and still
  # registers the small one as an ordinary lazy file.
  app_r <- readLines(file.path(out$dir, "app.R"))
  expect_silent(parse(text = app_r))
  txt <- paste(app_r, collapse = "\n")
  expect_match(txt, '__galleryPartFile', fixed = TRUE)
  expect_match(txt, 'list("data/big.bin", 2621440, 1048576, 3L)', fixed = TRUE)
  expect_match(txt, '"data/small.rds"', fixed = TRUE)

  # The parts concatenate to the original bytes, and no part is over the limit.
  dest <- tempfile("dest-")
  dir.create(dest)
  copy_served_files(stage, out$served, dest, out$split)
  parts <- file.path(dest, "files", "data", paste0("big.bin.part", 0:2))
  expect_true(all(file.exists(parts)))
  expect_false(file.exists(file.path(dest, "files", "data", "big.bin")))
  expect_true(all(file.size(parts) <= 1024^2))
  expect_identical(unlist(lapply(parts, function(p) readBin(p, "raw", file.size(p)))), big)
  expect_true(file.exists(file.path(dest, "files", "data", "small.rds")))
})

test_that("files under the limit are not split", {
  stage <- tempfile("stage-")
  dir.create(stage)
  saveRDS(1:10, file.path(stage, "a.rds"))
  expect_null(served_split_plan(stage, "a.rds", 1024^2))
})
