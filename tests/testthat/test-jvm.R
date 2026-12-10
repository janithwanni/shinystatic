# The JVM in the page (R/jvm.R) and the pure-R half of the synchronous
# rJava shim. The Java half is checked natively against the browser JVM by
# dev/cheerpj/parity/parity.R, and in a page by
# `node probe/fixture-state.mjs rjava-hello` and `node probe/flood-route.mjs`.

test_that("jars named in the app's code are served and put on the class path", {
  stage <- withr::local_tempdir()
  dir.create(file.path(stage, "java"))
  writeBin(as.raw(1:10), file.path(stage, "java", "greeter.jar"))
  writeLines(c('library(rJava)', '.jinit()', '.jaddClassPath("java/greeter.jar")',
               '.jaddClassPath("/abs/elsewhere.jar")', 'x <- "missing.jar"'), file.path(stage, "app.R"))
  jars <- app_jars(stage)
  expect_equal(jars$to, "java/greeter.jar")
  # declared app-relative jars count too; served ("files/...") ones are already mounts
  writeBin(as.raw(1:3), file.path(stage, "java", "extra.jar"))
  expect_setequal(app_jars(stage, c("java/extra.jar", "files/jars/x.jar"))$to, c("java/extra.jar", "java/greeter.jar"))
  expect_null(app_jars(withr::local_tempdir()))
})

test_that("prepare_jvm() adds app jars to the mounts, the class path and java_files to paths", {
  stage <- withr::local_tempdir()
  dir.create(file.path(stage, "java"))
  writeBin(as.raw(1:10), file.path(stage, "java", "g.jar"))
  writeLines('.jaddClassPath("java/g.jar")', file.path(stage, "app.R"))
  staged <- list(stage = stage, mounts = NULL, runtimes = list(list(
    name = "rJava", backend = "cheerpj",
    options = list(jars = list("files/jars/own.jar"), java_files = list(`data/store/` = "/files/store")))))
  out <- prepare_jvm(list(id = "x"), staged, character())
  expect_equal(out$mounts$to, "java/g.jar")
  expect_equal(unlist(out$runtimes[[1]]$options$jars), c("files/java/g.jar", "files/jars/own.jar"))
  expect_equal(out$runtimes[[1]]$options$paths, list(`data/store` = "/files/store"))
  # an app without the cheerpj backend is untouched
  other <- list(stage = stage, runtimes = list(list(name = "V8", backend = "js")))
  expect_identical(prepare_jvm(list(id = "x"), other), other)
})

test_that("java_files lists served files under the R path, split ones as parts", {
  served <- c("data/store/edges", "data/store/nodes", "data/other.rds")
  split <- data.frame(path = "data/store/edges", n = 2L)
  files <- jvm_file_list(list(`data/store` = "/files/store"), served, split)
  expect_equal(vapply(files, `[[`, "", "url"),
               c("files/data/store/edges.part0", "files/data/store/edges.part1", "files/data/store/nodes"))
  expect_equal(vapply(files, `[[`, "", "path"),
               c("/files/store/edges", "/files/store/edges", "/files/store/nodes"))
  expect_error(jvm_file_list(list(`data/none` = "/files/x"), served), "nothing is served under data/none")
})

test_that("the host script goes into the app page and its edit page, once", {
  app <- withr::local_tempdir()
  dir.create(file.path(app, "edit"))
  writeLines(c("<html><head>", "<script src=\"../shinystatic/start.js\" type=\"module\"></script>", "</head></html>"),
             file.path(app, "index.html"))
  writeLines(c("<html><head>", "</head></html>"), file.path(app, "edit", "index.html"))
  run <- list(options = list(version = 8, jars = list("files/a.jar")))
  finish_jvm_export(app, run, served = character())
  finish_jvm_export(app, run, served = character())
  html <- readLines(file.path(app, "index.html"))
  expect_equal(sum(grepl("jvm-host.js", html)), 1)
  expect_lt(grep("jvm-host.js", html), grep("start.js", html, fixed = TRUE))   # before shinylive starts
  expect_true(any(grepl('src="../runtimes/cheerpj/jvm-host.js"', readLines(file.path(app, "edit", "index.html")), fixed = TRUE)))
  spec <- jsonlite::fromJSON(file.path(app, "runtimes", "cheerpj", "jvm.json"))
  expect_equal(spec$appBase, "../../")
  expect_equal(spec$options$jars, "files/a.jar")
})

test_that("the site gets shinystatic's service worker, page script and runtime bridge", {
  dir <- withr::local_tempdir()
  got <- install_site_files(dir)
  for (f in c("shinystatic-sw.js", "shinystatic/start.js", "shinystatic/sw-site.js", "shinystatic/sw-runtime.js")) {
    expect_true(file.exists(file.path(dir, f)), info = f)
  }
  sw <- readLines(file.path(dir, "shinystatic-sw.js"))
  imports <- grep("^import ", sw, value = TRUE)
  # shinystatic's listeners first, so they can answer before shinylive's.
  expect_equal(imports, c('import "./shinystatic/sw-runtime.js";', 'import "./shinystatic/sw-site.js";',
                          'import "./shinylive-sw.js";'))
})

test_that("the page template loads start.js with the app id, and keeps shinylive's slots", {
  html <- paste(readLines(file.path(site_template_dir(), "index.html")), collapse = "\n")
  expect_match(html, 'src="./{{REL_PATH}}shinystatic/start.js"', fixed = TRUE)
  expect_match(html, 'data-shinystatic-app="{{SHINYSTATIC_APP}}"', fixed = TRUE)
  for (slot in c("{{{ include_in_head }}}", "{{{ include_before_body }}}", "{{{ include_after_body }}}", "{{APP_ENGINE}}")) {
    expect_match(html, slot, fixed = TRUE)
  }
  expect_false(grepl("load-shinylive-sw", html, fixed = TRUE))
  expect_true(file.exists(file.path(site_template_dir(), "edit", "index.html")))
})

test_that("each app's package list holds only its packages and their dependencies", {
  dir <- withr::local_tempdir()
  pkgs <- file.path(dir, "shinylive", "webr", "packages")
  dir.create(pkgs, recursive = TRUE)
  meta <- list(a = list(name = "a", deps = "b"), b = list(name = "b", deps = character()),
               c = list(name = "c", deps = character()))
  saveRDS(meta, file.path(pkgs, "metadata.rds"))
  dir.create(file.path(dir, "app1"))
  jsonlite::write_json(list(list(name = "app.R", content = "library(a)\nshiny::shinyApp(NULL, NULL)", type = "text"),
                            list(name = "data.csv", content = "library(c)", type = "text")),
                       file.path(dir, "app1", "app.json"), auto_unbox = TRUE)
  expect_equal(write_app_metadata(dir), 1L)
  got <- readRDS(file.path(dir, "app1", "_shinystatic", "metadata.rds"))
  expect_setequal(names(got), c("a", "b"))       # not c: data.csv is not R code
  # Without deps (augment_metadata() did not run), no list: the site's is used.
  meta$a$deps <- NULL
  saveRDS(meta, file.path(pkgs, "metadata.rds"))
  expect_equal(write_app_metadata(dir), 0L)
})

test_that("placeholders are empty files, even over a real one", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "data"))
  writeBin(as.raw(1:100), file.path(dir, "data", "big.pbf"))
  write_placeholders(dir, list("data/big.pbf", "data/new/x.osm.pbf"))
  expect_equal(file.size(file.path(dir, c("data/big.pbf", "data/new/x.osm.pbf"))), c(0, 0))
})

test_that("a runtime ships only what its SHIP file lists", {
  files <- runtime_ship_files(ss_resource("runtimes", "cheerpj"))
  expect_setequal(files, c("index.js", "jvm-worker.js", "jvm-host.js", "rj/rj.jar"))
  expect_true(file.exists(ss_resource("runtimes", "cheerpj", "rj", "rj.jar")))
})

# ---- the rJava shim's R half -------------------------------------------------

rj <- new.env()
assign(".packageName", "rJava", rj)  # the S4 classes in classes.R are defined in a package
for (f in list.files(ss_resource("shims", "rJava", "R"), full.names = TRUE)) sys.source(f, rj)

test_that("R values are typed as rJava passes them", {
  expect_equal(rj$.arg(1.5), list(t = "D", v = 1.5))
  expect_equal(rj$.arg(2L), list(t = "I", v = 2L))
  expect_equal(rj$.arg(TRUE), list(t = "Z", v = TRUE))
  expect_equal(rj$.arg("a"), list(t = "S", v = "a"))
  expect_equal(rj$.arg(NULL), list(t = "null"))
  expect_equal(rj$.arg(c(1, 2))$t, "[D")
  expect_equal(rj$.arg(c(1, NA, Inf))$v, I(list(1, "NaN", "Inf")))
  expect_equal(rj$.arg(letters[1:2])$t, "[S")
  expect_equal(rj$.arg(factor("x")), list(t = "S", v = "x"))
  expect_error(rj$.arg(list(1)), "use .jarray")
  ref <- rj$.jref(7L, "java.lang.Object")
  expect_equal(rj$.arg(ref), list(t = "ref", i = 7L))
  expect_equal(rj$.arg(rj$.jnull()), list(t = "null"))
})

test_that(".jcast gives a .jarray its element type, as reflection needs", {
  arr <- rj$.jarray(list(rj$.jref(1L, "x.P"), rj$.jref(2L, "x.P")))
  a <- rj$.arg(arr)
  expect_equal(a$c, "java.lang.Object")
  a <- rj$.arg(rj$.jcast(arr, "[Lcom/graphhopper/config/Profile;"))
  expect_equal(a$t, "[L")
  expect_equal(a$c, "com.graphhopper.config.Profile")
  expect_equal(vapply(a$v, `[[`, 0L, "i"), c(1L, 2L))
  expect_equal(rj$.arg(rj$.jarray(c(1L, 2L)))$t, "[I")
})

test_that("results convert by return signature", {
  expect_identical(rj$.result(list(t = "I", v = 3), "I"), 3L)
  expect_identical(rj$.result(list(t = "[D", v = list(1, "NaN", 2.5))), c(1, NaN, 2.5))
  expect_identical(rj$.result(list(t = "[Z", v = list(TRUE, FALSE))), c(TRUE, FALSE))
  expect_identical(rj$.result(list(t = "[S", v = list("a", NULL))), c("a", NA))
  expect_true(rj$is.jnull(rj$.result(list(t = "null"), "Lx;")))
  expect_null(rj$.result(list(t = "null"), "S"))
  o <- rj$.result(list(t = "obj", c = "x.Y", ref = 4))
  expect_s3_class(o, "jobjRef")
  expect_equal(rj$.jclass(o), "x.Y")
  l <- rj$.result(list(t = "objarray", c = "x.Y", v = list(list(t = "obj", c = "x.Y", ref = 5), list(t = "null"))))
  expect_length(l, 2)
  expect_true(rj$is.jnull(l[[2]]))
})

test_that("named arguments in ... are not passed to Java, as in rJava", {
  expect_equal(rj$.positional(1, class.loader = NULL, "a"), list(1, "a"))
})

test_that("R paths the app hands to Java are mapped by `paths`", {
  rj$.STATE$spec <- list(options = list(paths = list(`data/store` = "/files/store")))
  on.exit(rj$.STATE$spec <- NULL)
  expect_equal(rj$.map_paths(list("data/store", "data/store/edges", "data/storex", 1)),
               list("/files/store", "/files/store/edges", "data/storex", 1))
})

test_that("a Java exception is an R error classed by the exception", {
  e <- tryCatch(rj$.java_error("java.lang.NumberFormatException: For input string: \"x\""), error = identity)
  expect_s3_class(e, "NumberFormatException")
  expect_s3_class(e, "Exception")
  expect_match(conditionMessage(e), "^java.lang.NumberFormatException: For input")
})

test_that("without a page JVM the shim says how to get one", {
  withr::local_envvar(SHINYSTATIC_JVM = "")
  expect_error(rj$.jvm_url(), "backend: cheerpj")
  expect_equal(rj$.gallery_boot(), "pending")
})

test_that("a jar that is not on the class path is refused with the fix", {
  rj$.STATE$spec <- list(options = list(jars = list("files/java/g.jar")))
  on.exit(rj$.STATE$spec <- NULL)
  expect_silent(rj$.jaddClassPath("java/g.jar"))
  expect_error(rj$.jaddClassPath("other.jar"), "options: jars:")
})

test_that("a standalone export credits CheerpJ on the app's page, once", {
  d <- tempfile("app-")
  dir.create(d)
  writeLines(c("<html><body>", "<div id=app></div>", "  </body></html>"), file.path(d, "index.html"))
  runs <- list(list(name = "rJava", backend = "cheerpj"))
  expect_true(add_credit_notice(d, runs))
  expect_false(add_credit_notice(d, runs))
  html <- paste(readLines(file.path(d, "index.html")), collapse = "\n")
  expect_match(html, "Built with CheerpJ", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr("shinystatic-credit", html))), 1)
  expect_false(add_credit_notice(d, list(list(name = "V8", backend = "js"))))
})
