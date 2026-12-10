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
    eval(parse(text = lines), list(states = states))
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

test_that("the boot patch anchors exist once in shinylive.js and apply cleanly", {
  # The test library has no shinylive package; read its asset cache directly.
  v <- read_config()$assets_version %||% "*"
  js_file <- c(Sys.glob(path.expand(sprintf("~/Library/Caches/shinylive/shinylive-%s/shinylive/shinylive.js", v))), "")[1]
  skip_if_not(file.exists(js_file), "shinylive assets not available")
  dir <- tempfile("export-")
  dir.create(file.path(dir, "shinylive"), recursive = TRUE)
  file.copy(js_file, file.path(dir, "shinylive", "shinylive.js"))
  expect_equal(patch_shinylive_js(dir), "patched")
  js <- readLines(file.path(dir, "shinylive", "shinylive.js"), warn = FALSE)
  at_boot <- grep(BOOT_MARKER, js, fixed = TRUE)
  at_start <- grep('.start_app(appName, appDir, devMode)', js, fixed = TRUE)
  expect_length(at_boot, 1)
  # The wait comes before .start_app(), which is what sources app.R.
  expect_true(at_boot < at_start[1])
  expect_equal(patch_shinylive_js(dir), "already patched")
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
