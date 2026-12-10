test_that("runtimes: is a map of shim names with a backend and options", {
  runs <- normalise_runtimes(list(
    rJava = list(backend = "cheerpj", jars = c("a.jar", "b.jar")),
    reticulate = NULL
  ))
  expect_equal(names(runs), c("rJava", "reticulate"))
  expect_equal(runs$rJava$backend, "cheerpj")
  expect_equal(runs$rJava$options$jars, c("a.jar", "b.jar"))
  expect_equal(runs$reticulate$backend, "pyodide")
  expect_length(runs$reticulate$options, 0)
  expect_length(normalise_runtimes(NULL), 0)
  expect_error(normalise_runtimes(list(list(backend = "x"))), "needs a name")
  expect_error(normalise_runtimes(list("not a package" = NULL)), "R package names")
})

test_that("a shim is found by its package name and ships like a local build", {
  root <- tempfile("root-")
  dir.create(file.path(root, "shims", "rJava"), recursive = TRUE)
  writeLines(c(
    "Package: rJava", "Version: 1.0-0", "Title: Shim", "Description: x",
    "Author: a", "Maintainer: a <a@example.com>", "License: MIT",
    "Imports: methods"
  ), file.path(root, "shims", "rJava", "DESCRIPTION"))
  withr::local_options(shinystatic.resources = root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  info <- shim_info("rJava")
  expect_equal(info$package, "rJava")
  expect_equal(info$kind, "shim")
  expect_equal(info$version, "1.0-0")
  expect_equal(info$deps, "methods")
  expect_true(info$path == file.path(root, "shims", "rJava"))
  # build_info() prefers the shim over the project library.
  expect_equal(build_info("rJava", list())$kind, "shim")
  expect_null(shim_info("no-such-shim"))
})

test_that("resolve_runtimes reports which pieces exist, stage_runtimes copies them", {
  root <- tempfile("root-")
  dir.create(file.path(root, "shims", "rJava"), recursive = TRUE)
  writeLines(c("Package: rJava", "Version: 0.1.0", "Title: x", "Description: x",
               "Author: a", "Maintainer: a <a@example.com>", "License: MIT"),
             file.path(root, "shims", "rJava", "DESCRIPTION"))
  dir.create(file.path(root, "runtimes", "cheerpj", "jars"), recursive = TRUE)
  writeLines("export default {}", file.path(root, "runtimes", "cheerpj", "index.js"))
  writeLines("jar", file.path(root, "runtimes", "cheerpj", "jars", "ghtools.jar"))
  withr::local_options(shinystatic.resources = root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  runs <- resolve_runtimes(normalise_runtimes(list(rJava = list(backend = "cheerpj"))))
  expect_true(runs[[1]]$shim_ok)
  expect_true(runs[[1]]$backend_ok)
  expect_equal(runs[[1]]$package, "rJava")

  broken <- resolve_runtimes(normalise_runtimes(list(
    rJava = list(backend = "teavm"), nope = list(backend = "cheerpj"))))
  expect_false(broken[[1]]$backend_ok)
  expect_false(broken[[2]]$shim_ok)

  out <- file.path(tempfile("app-"), "")
  dir.create(out, recursive = TRUE)
  on.exit(unlink(out, recursive = TRUE), add = TRUE)
  stage_runtimes(runs, out)
  expect_true(file.exists(file.path(out, "runtimes", "cheerpj", "index.js")))
  expect_true(file.exists(file.path(out, "runtimes", "cheerpj", "jars", "ghtools.jar")))
})

test_that("the runtime prelude points the shim at the app's runtimes folder", {
  runs <- normalise_runtimes(list(rJava = list(backend = "cheerpj")))
  code <- runtime_prelude("my-app", runs)
  expect_silent(parse(text = code))
  txt <- paste(code, collapse = "\n")
  expect_true(startsWith(txt, RUNTIME_MARKER))
  expect_match(txt, '"../../my-app/runtimes/"', fixed = TRUE)
  expect_match(txt, "cheerpj", fixed = TRUE)
  expect_false(grepl("webr::", txt, fixed = TRUE))
})

test_that("an app with runtimes but no served files still gets a prelude", {
  stage <- tempfile("stage-")
  dir.create(stage)
  writeLines("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", file.path(stage, "app.R"))
  app <- list(id = "t-runtime", files = list())
  runs <- resolve_runtimes(normalise_runtimes(list(rJava = list(backend = "cheerpj"))))
  out <- export_source_dir(app, list(stage = stage, runtimes = runs))
  on.exit(unlink(out$dir, recursive = TRUE), add = TRUE)
  expect_equal(out$served, character())
  app_r <- readLines(file.path(out$dir, "app.R"))
  expect_true(startsWith(app_r[1], RUNTIME_MARKER))
  # rJava's JVM must be up first, so the app's code is wrapped (boot_wrap_lines()).
  expect_equal(tail(app_r, 2), c("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", "}"))
})

test_that("both preludes are added, served files first", {
  stage <- tempfile("stage-")
  dir.create(file.path(stage, "data"), recursive = TRUE)
  writeLines("shiny::shinyApp(shiny::fluidPage(), function(input, output) {})", file.path(stage, "app.R"))
  writeLines("a", file.path(stage, "data", "x.csv"))
  app <- list(id = "t-both", files = list(serve = list("data/**")))
  runs <- normalise_runtimes(list(rJava = list(backend = "cheerpj")))
  out <- export_source_dir(app, list(stage = stage, runtimes = runs))
  on.exit(unlink(out$dir, recursive = TRUE), add = TRUE)
  app_r <- readLines(file.path(out$dir, "app.R"))
  expect_true(startsWith(app_r[1], SERVED_MARKER))
  expect_true(any(startsWith(app_r, RUNTIME_MARKER)))
  expect_lt(match(TRUE, startsWith(app_r, RUNTIME_MARKER)), length(app_r))
})

test_that("declared runtime options reach R as parsable JSON in the prelude", {
  runs <- normalise_runtimes(list(rJava = list(
    backend = "cheerpj",
    options = list(version = 8, jars = c("files/jars/a.jar", "files/jars/b.jar"))
  )))
  code <- runtime_prelude("my-app", runs)
  expect_silent(parse(text = code))
  line <- grep("GALLERY_RUNTIME_RJAVA", code, value = TRUE)
  expect_length(line, 1)
  # The value has to survive parse() as a single string, then JSON, then a list.
  env <- new.env()
  eval(parse(text = line), envir = env)
  spec <- jsonlite::fromJSON(Sys.getenv("GALLERY_RUNTIME_RJAVA"))
  expect_equal(spec$backend, "cheerpj")
  expect_equal(spec$options$version, 8)
  expect_equal(spec$options$jars, c("files/jars/a.jar", "files/jars/b.jar"))
})

test_that("a package that uses the rJava shim ships without its java/ folder", {
  root <- tempfile("root-")
  dir.create(file.path(root, "shims", "rJava"), recursive = TRUE)
  writeLines(c("Package: rJava", "Version: 1.0-0", "Title: Shim", "Description: x",
               "Author: a", "Maintainer: a <a@example.com>", "License: MIT"),
             file.path(root, "shims", "rJava", "DESCRIPTION"))
  withr::local_options(shinystatic.resources = root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  make_pkg <- function(imports) {
    d <- file.path(tempfile("pkg-"), "javapkg")
    dir.create(file.path(d, "java"), recursive = TRUE)
    writeLines("jar", file.path(d, "java", "big.jar"))
    writeLines(c("Package: javapkg", "Version: 0.1", paste("Imports:", imports)),
               file.path(d, "DESCRIPTION"))
    d
  }
  uses <- make_pkg("methods, rJava (>= 1.0)")
  expect_true(drop_java_payload(uses, c("javapkg", "rJava"), list()))
  expect_false(dir.exists(file.path(uses, "java")))

  # Kept when rJava does not ship (a real JVM would need the jars) ...
  kept <- make_pkg("rJava")
  expect_false(drop_java_payload(kept, "javapkg", list()))
  expect_true(dir.exists(file.path(kept, "java")))
  # ... and when the package does not use rJava at all.
  other <- make_pkg("methods")
  expect_false(drop_java_payload(other, c("javapkg", "rJava"), list()))
  expect_true(dir.exists(file.path(other, "java")))
})

test_that("a runtime jar over the limit is split into jars that hold every class once", {
  skip_if(!nzchar(Sys.which("zip")), "needs zip")
  src <- tempfile("jarsrc-")
  dir.create(file.path(src, "META-INF"), recursive = TRUE)
  dir.create(file.path(src, "a", "b"), recursive = TRUE)
  writeLines("Manifest-Version: 1.0", file.path(src, "META-INF", "MANIFEST.MF"))
  writeLines("sig", file.path(src, "META-INF", "SIGNER.SF"))
  set.seed(1)
  for (i in 1:12) writeBin(as.raw(sample(0:255, 40000, TRUE)), file.path(src, "a", "b", sprintf("C%02d.class", i)))
  jar <- tempfile(fileext = ".jar")
  withr::with_dir(src, system2("zip", c("-q", "-r", "-X", jar, ".")))
  limit <- 150000
  out <- tempfile("parts-")

  parts <- split_jar(jar, out, limit)
  expect_gt(length(parts), 2)
  expect_true(all(file.size(parts) <= limit))
  names <- unlist(lapply(parts, function(p) utils::unzip(p, list = TRUE)$Name))
  expect_setequal(names, c("META-INF/MANIFEST.MF", sprintf("a/b/C%02d.class", 1:12)))
  expect_equal(utils::unzip(parts[1], list = TRUE)$Name[1], "META-INF/MANIFEST.MF")
  # Cached: a second call returns the same files without repacking.
  t <- file.mtime(parts)
  expect_equal(split_jar(jar, out, limit), parts)
  expect_equal(file.mtime(parts), t)

  # And the build swaps the mount and the class path entry for the parts.
  withr::local_options(shinystatic.workdir = tempfile("root-"))
  dir.create(getOption("shinystatic.workdir"))
  staged <- list(
    stage = tempfile(),
    mounts = data.frame(from = c(jar, jar), to = c("jars/big.jar", "data/x.bin"), size = file.size(jar)),
    runtimes = list(list(name = "rJava", backend = "cheerpj",
                         options = list(jars = list("files/jars/small.jar", "files/jars/big.jar"))))
  )
  staged$mounts$from[1] <- file.path(dirname(jar), "big.jar")
  file.copy(jar, staged$mounts$from[1])
  got <- split_runtime_jars(list(id = "t"), staged, list(limits = list(max_file_mib = limit / 1024^2)))
  jars <- unlist(got$runtimes[[1]]$options$jars)
  expect_equal(jars[1], "files/jars/small.jar")
  expect_true(all(grepl("^files/jars/big\\.part[0-9]+\\.jar$", jars[-1])))
  expect_false("jars/big.jar" %in% got$mounts$to)
  expect_true("data/x.bin" %in% got$mounts$to)
  expect_equal(sum(grepl("^jars/big\\.part", got$mounts$to)), length(jars) - 1)
})

test_that("a shim the app needs but did not declare is turned on with its default backend", {
  a <- list(packages = list(closure = list(
    list(package = "ghroute", source = "local"),
    list(package = "rJava", source = "missing"),
    list(package = "reticulate", source = "missing"),
    list(package = "notashim", source = "missing"),
    list(package = "V8", source = "wasm-repo"))))
  expect_setequal(implied_runtimes(a, character()), c("rJava", "reticulate", "V8"))
  expect_setequal(implied_runtimes(a, c("rJava", "V8")), "reticulate")
  runs <- normalise_runtimes(list(V8 = NULL, reticulate = list(), rJava = list(), other = list()))
  expect_equal(vapply(runs, `[[`, "", "backend"),
               c(V8 = "js", reticulate = "pyodide", rJava = "cheerpj", other = "cheerpj"))
})
