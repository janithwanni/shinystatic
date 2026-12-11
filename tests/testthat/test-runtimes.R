# The reticulate (pyodide) and V8 (js) runtimes: the builder pieces and the
# pure-R half of the reticulate shim. The browser half is checked by
# `node probe/fixture-state.mjs reticulate-hello` / `v8-hello`.

test_that("pyodide and cheerpj runtimes get a boot file; js does not", {
  runs <- list(list(name = "reticulate", package = "reticulate", backend = "pyodide",
                    options = list(packages = list("numpy"))))
  lines <- boot_file_lines("my-app", runs)
  expect_silent(parse(text = lines))
  txt <- paste(lines, collapse = "\n")
  expect_match(txt, 'Sys.setenv(GALLERY_RUNTIMES = "../../my-app/runtimes/")', fixed = TRUE)
  expect_match(txt, "GALLERY_RUNTIME_RETICULATE", fixed = TRUE)
  expect_match(txt, 'asNamespace("reticulate")', fixed = TRUE)
  jvm <- paste(boot_file_lines("x", list(list(name = "rJava", package = "rJava", backend = "cheerpj"))), collapse = "\n")
  expect_match(jvm, 'asNamespace("rJava")', fixed = TRUE)
  expect_null(boot_file_lines("x", list(list(name = "V8", package = "V8", backend = "js"))))
})

test_that("the boot file combines states: an error wins, then pending", {
  # Natively the shim's .gallery_boot() answers "ready"; check the combining logic.
  fake <- function(states) {
    env <- new.env()
    lines <- gsub('get\\(".gallery_boot", envir = asNamespace\\("([^"]+)"\\)\\)\\(\\)', 'states[["\\1"]]',
                 boot_file_lines("x", lapply(names(states), function(p)
                   list(name = p, package = p, backend = "pyodide", options = list()))))
    lines <- lines[!startsWith(lines, "Sys.setenv(")]
    suppressMessages(eval(parse(text = lines), list(states = states)))
  }
  expect_equal(fake(list(a = "ready", b = "ready")), "ready")
  expect_equal(fake(list(a = "ready", b = "pending")), "pending")
  expect_equal(fake(list(a = "pending", b = "error: no wasm")), "error: no wasm")
})

test_that("the Pyodide package closure follows the lock file's depends", {
  lock <- list(info = list(version = "0.27.7"), packages = list(
    pandas = list(file_name = "pandas.whl", depends = list("numpy", "python-dateutil")),
    numpy = list(file_name = "numpy.whl", depends = list()),
    `python-dateutil` = list(file_name = "dateutil.whl", depends = list("six")),
    six = list(file_name = "six.whl", depends = list())
  ))
  cl <- pyodide_closure(list("Pandas"), lock)
  expect_setequal(cl$packages, c("pandas", "numpy", "python-dateutil", "six"))
  expect_setequal(cl$files, c("pandas.whl", "numpy.whl", "dateutil.whl", "six.whl"))
  expect_length(cl$unknown, 0)
  expect_equal(pyodide_closure(list("python_dateutil", "sklearn"), lock)$unknown, "sklearn")
})

test_that("stage_pyodide copies the core and only the needed wheels", {
  dist <- tempfile("dist-")
  dir.create(dist)
  for (f in c(PYODIDE_CORE[PYODIDE_CORE != "pyodide-lock.json"], "numpy.whl", "scipy.whl")) writeLines(f, file.path(dist, f))
  jsonlite::write_json(list(info = list(version = "0.27.7"), packages = list(
    numpy = list(file_name = "numpy.whl", depends = list()),
    scipy = list(file_name = "scipy.whl", depends = list("numpy"))
  )), file.path(dist, "pyodide-lock.json"), auto_unbox = TRUE)
  local_mocked_bindings(pyodide_dist_dir = function(cfg = NULL) dist)

  out <- tempfile("site-")
  res <- stage_pyodide(out, list("numpy"), cfg = list())
  got <- list.files(file.path(out, "shinylive", "pyodide"))
  expect_setequal(got, c(PYODIDE_CORE, "numpy.whl"))
  expect_equal(res$version, "0.27.7")
  expect_error(stage_pyodide(out, list("torch"), cfg = list()), "Not Pyodide packages")
})

test_that("Pyodide 314's layout is recognised: an ES-module core, and its version from the loader", {
  classic <- withr::local_tempdir()
  writeLines("x", file.path(classic, "pyodide.asm.js"))
  expect_equal(pyodide_core_files(classic), PYODIDE_CORE)
  modern <- withr::local_tempdir()
  writeLines("x", file.path(modern, "pyodide.asm.mjs"))
  expect_equal(pyodide_core_files(modern), PYODIDE_CORE_MODULE)
  expect_true(all(c("pyodide.mjs", "pyodide.asm.mjs") %in% PYODIDE_CORE_MODULE))
  expect_false("pyodide.asm.js" %in% PYODIDE_CORE_MODULE)

  # 0.27 names its version in the lock file; 314 does not, and pyodide.js carries it.
  expect_equal(pyodide_version(classic, list(info = list(version = "0.27.7"))), "0.27.7")
  writeLines('i(xe,"getInstantiateWasmFunc");var ee="314.0.7";function A(e){}', file.path(modern, "pyodide.js"))
  expect_equal(pyodide_version(modern, list(info = list(python = "3.14.2"))), "314.0.7")
  unlink(file.path(modern, "pyodide.js"))
  expect_equal(pyodide_version(modern, list(info = list(python = "3.14.2"))), "for Python 3.14.2")
})

test_that("stage_pyodide ships Pyodide 314's module core, not the old classic one", {
  dist <- tempfile("dist-")
  dir.create(dist)
  for (f in c(PYODIDE_CORE_MODULE[PYODIDE_CORE_MODULE != "pyodide-lock.json"], "numpy.whl")) writeLines(f, file.path(dist, f))
  writeLines('i(xe,"getInstantiateWasmFunc");var ee="314.0.7";', file.path(dist, "pyodide.js"))
  jsonlite::write_json(list(info = list(abi_version = "2026_0", python = "3.14.2"), packages = list(
    numpy = list(file_name = "numpy.whl", depends = list()),
    libopenblas = list(file_name = "libopenblas.zip", depends = list(), package_type = "shared_library")
  )), file.path(dist, "pyodide-lock.json"), auto_unbox = TRUE)
  local_mocked_bindings(pyodide_dist_dir = function(cfg = NULL) dist)

  out <- tempfile("site-")
  res <- stage_pyodide(out, list("numpy"), cfg = list())
  expect_setequal(list.files(file.path(out, "shinylive", "pyodide")), c(PYODIDE_CORE_MODULE, "numpy.whl"))
  expect_equal(res$version, "314.0.7")
})

test_that("app.R runs the app's code once the runtimes are up, and a stand-in before", {
  dir <- withr::local_tempdir()
  writeLines(c("as.character(Sys.getenv('TEST_BOOT_STATE'))"), file.path(dir, BOOT_FILE))
  writeLines(wait_file_lines(), file.path(dir, WAIT_FILE))
  body <- c("ran <- TRUE", "list(app = 'the app')")
  lines <- boot_wrap_lines(body)
  expect_silent(parse(text = lines))
  writeLines(lines, file.path(dir, "app.R"))
  run <- function(state) {
    withr::local_envvar(TEST_BOOT_STATE = state)
    withr::local_options(shinystatic.started = NULL)
    withr::local_dir(dir)
    env <- new.env()
    list(value = source("app.R", local = env)$value, env = env)
  }
  ready <- run("ready")
  expect_equal(ready$value, list(app = "the app"))
  expect_true(ready$env$ran)                      # the app's top level is app.R's
  expect_equal(suppressMessages(run("error: no wasm"))$value, list(app = "the app"))
  pending <- run("pending")
  expect_s3_class(pending$value, "shiny.appobj")
  expect_null(pending$env$ran)
  skip_if_not_installed("shiny")
  withr::local_envvar(TEST_BOOT_STATE = "pending")
  res <- pending$value$httpHandler(list(PATH_INFO = "/"))
  expect_equal(res$status, 200L)
  expect_match(res$content, "location.reload", fixed = TRUE)
  expect_false(grepl("</head>", res$content, fixed = TRUE))   # shinylive injects its socket there
  expect_equal(pending$value$httpHandler(list(PATH_INFO = "/x.js"))$status, 503L)
})

test_that("an app with boot runtimes gets the wrapper; one without keeps its app.R", {
  stage <- withr::local_tempdir()
  writeLines(c("library(shiny)", "shinyApp(fluidPage(), function(input, output) {})"), file.path(stage, "app.R"))
  local_mocked_bindings(ss_work = function(...) file.path(withr::local_tempdir(.local_envir = globalenv()), ...))
  py <- list(list(name = "reticulate", package = "reticulate", backend = "pyodide", options = list()))
  src <- export_source_dir(list(id = "a", files = list()), list(stage = stage, runtimes = py), cfg = list(limits = list(max_file_mib = 25)))
  app <- readLines(file.path(src$dir, "app.R"))
  expect_true(file.exists(file.path(src$dir, BOOT_FILE)))
  expect_true(file.exists(file.path(src$dir, WAIT_FILE)))
  expect_silent(parse(text = app))
  expect_lt(grep("GALLERY_RUNTIMES", app)[1], grep(BOOT_FILE, app, fixed = TRUE)[1])
  expect_equal(tail(app, 1), "}")

  js <- list(list(name = "V8", package = "V8", backend = "js", options = list()))
  src <- export_source_dir(list(id = "b", files = list()), list(stage = stage, runtimes = js), cfg = list(limits = list(max_file_mib = 25)))
  app <- readLines(file.path(src$dir, "app.R"))
  expect_false(file.exists(file.path(src$dir, WAIT_FILE)))
  expect_equal(tail(app, 1), "shinyApp(fluidPage(), function(input, output) {})")
  expect_true(any(grepl("SHINYSTATIC_JS", app, fixed = TRUE)))
})

test_that("the bridge lines read the token from webR's per-page address", {
  lines <- runtime_bridge_lines()
  expect_silent(parse(text = lines))
  u <- "https://x.github.io/site/_ss/my%2Fapp/tok-123/shinylive/webr/webr-worker.js"
  m <- regmatches(u, regexec("^(.*)/_ss/[^/]+/([^/]+)/", u))[[1]]
  expect_equal(m[2:3], c("https://x.github.io/site", "tok-123"))
})

# ---- the reticulate shim's R half ---------------------------------------------

shim_env <- function() {
  env <- new.env()
  for (f in list.files(ss_resource("shims", "reticulate", "R"), full.names = TRUE)) sys.source(f, env)
  env
}

test_that("R values are tagged as reticulate converts them", {
  e <- shim_env()
  j <- function(x) as.character(jsonlite::toJSON(e$.enc(x), auto_unbox = TRUE, null = "null", na = "null", digits = NA))
  expect_equal(j(1.5), '{"t":"dbl","v":[1.5],"scalar":true,"names":null}')
  expect_equal(j(c(1L, NA)), '{"t":"int","v":[1,null],"scalar":false,"names":null}')
  expect_equal(j(c(1, NA, NaN, Inf)), '{"t":"dbl","v":[1,"NA","NaN","Inf"],"scalar":false,"names":null}')
  expect_equal(j(c(a = TRUE)), '{"t":"lgl","v":[true],"scalar":false,"names":["a"]}')
  expect_equal(j(matrix(1:4, 2)), '{"t":"array","type":"int","dim":[2,2],"v":[1,2,3,4]}')
  expect_match(j(data.frame(x = 1:2, f = factor(c("b", "a")))), '"t":"df"', fixed = TRUE)
  expect_match(j(data.frame(x = 1:2, f = factor(c("b", "a")))), '{"t":"factor","levels":["a","b"],"v":[2,1]}', fixed = TRUE)
  expect_equal(j(NULL), '{"t":"null"}')
  expect_error(e$.enc(function(x) x), "cannot be passed to Python")
  expect_error(e$.enc(1i), "cannot be converted")
})

test_that("Python values come back as R values", {
  e <- shim_env()
  dec <- function(json) e$.dec(jsonlite::fromJSON(json, simplifyVector = FALSE))
  expect_identical(dec('{"t":"int","v":[1,null,3]}'), c(1L, NA, 3L))
  expect_identical(dec('{"t":"dbl","v":[1.5,"NaN","-Inf",null]}'), c(1.5, NaN, -Inf, NA))
  expect_identical(dec('{"t":"chr","v":["a",null]}'), c("a", NA))
  expect_equal(dim(dec('{"t":"dbl","v":[1,2,3,4,5,6],"dim":[2,3]}')), c(2L, 3L))
  expect_identical(dec('{"t":"list","names":["a","b"],"v":[{"t":"lgl","v":[true]},{"t":"null"}]}'),
                   list(a = TRUE, b = NULL))
  df <- dec('{"t":"df","names":["n","f"],"cols":[{"t":"dbl","v":[1,2]},{"t":"factor","levels":["x","y"],"v":[2,null]}],"rownames":["r1","r2"]}')
  expect_equal(df$n, c(1, 2))
  expect_equal(df$f, factor(c("y", NA), levels = c("x", "y")))
  expect_equal(rownames(df), c("r1", "r2"))
  expect_equal(dec('{"t":"date","v":[0]}'), as.Date("1970-01-01"))
})

test_that("the shims refuse loudly outside the browser", {
  e <- shim_env()
  expect_error(e$.runtime_up(), "only works inside the browser bundle")
  expect_equal(e$.gallery_boot(), "ready")
  v8 <- new.env()
  for (f in list.files(ss_resource("shims", "V8", "R"), full.names = TRUE)) sys.source(f, v8)
  withr::local_envvar(SHINYSTATIC_JS = NA)
  expect_error(v8$v8(), "only works inside a shinystatic site")
})

test_that("the V8 shim sends each call to the page's JavaScript runtime", {
  v8 <- new.env()
  for (f in list.files(ss_resource("shims", "V8", "R"), full.names = TRUE)) sys.source(f, v8)
  sent <- list()
  # A stand-in for runtimes/js: answers as index.js does.
  v8$.post <- function(body) {
    m <- jsonlite::fromJSON(body, simplifyVector = FALSE)
    sent[[length(sent) + 1]] <<- m
    value <- switch(m$op,
      create = 7L,
      reset = TRUE,
      validate = !grepl("^fun=function \\($", m$src),
      eval = if (grepl("throw", m$src)) list(error = "Error: boom", console = list())
             else list(ok = if (m$mode == "json") "[1,2]" else "x", undef = FALSE, console = if (m$mode == "json") list("hi") else list()))
    list(status = 200L, body = as.character(jsonlite::toJSON(list(ok = TRUE, value = value), auto_unbox = TRUE)))
  }
  ctx <- v8$v8()
  expect_equal(sent[[1]]$op, "create")
  expect_equal(sent[[2]][c("op", "ctx", "mode", "await")], list(op = "eval", ctx = 7L, mode = "string", await = FALSE))
  expect_output(expect_equal(ctx$get("p", await = TRUE), 1:2), "hi")
  expect_true(sent[[3]]$await)
  expect_equal(sent[[3]]$mode, "json")
  expect_error(ctx$eval("throw 1"), "boom")
  ctx$reset()
  expect_equal(sent[[5]][c("op", "ctx")], list(op = "reset", ctx = 7L))
})

test_that("apps on CheerpJ carry its required notice", {
  cr <- runtime_credits(list(list(backend = "cheerpj"), list(backend = "js")))
  expect_length(cr, 1)
  expect_equal(cr[[1]]$text, "Built with CheerpJ")
  expect_length(runtime_credits(NULL), 0)
})

test_that("the Python packages an app needs are read from its R and Python code", {
  d <- tempfile("pyapp-")
  dir.create(file.path(d, "py"), recursive = TRUE)
  writeLines(c('np <- reticulate::import("numpy")', "sk <- import('sklearn.linear_model')",
               'py_require("pandas")', 'x <- important("nope")'), file.path(d, "app.R"))
  writeLines(c("import os, sys", "from scipy.stats import norm", "  import matplotlib.pyplot as plt",
               "# import commented"), file.path(d, "py", "stats.py"))
  expect_setequal(python_imports(d), c("numpy", "sklearn", "pandas", "os", "scipy", "matplotlib"))
  lock <- list(packages = list(
    numpy = list(imports = list("numpy")), `scikit-learn` = list(imports = list("sklearn")),
    pandas = list(imports = list("pandas")), scipy = list(imports = list("scipy")),
    matplotlib = list(imports = list("matplotlib", "pylab")), regex = list(imports = list("regex"))))
  expect_setequal(pyodide_packages_for(python_imports(d), lock),
                  c("numpy", "scikit-learn", "pandas", "scipy", "matplotlib"))
})
