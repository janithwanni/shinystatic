new_app <- function(dir, yml = NULL) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  writeLines("library(shiny); shinyApp(fluidPage(), function(input, output) {})", file.path(dir, "app.R"))
  if (!is.null(yml)) writeLines(yml, file.path(dir, "_shinystatic.yml"))
  dir
}

test_that("errors for people carry the fix on their own line, without an R call", {
  e <- tryCatch(ss_abort("It broke.", c("Do this.", "Or that.")), error = identity)
  expect_s3_class(e, "shinystatic_error")
  expect_null(conditionCall(e))
  expect_equal(e$fix, c("Do this.", "Or that."))
  expect_match(conditionMessage(e), "^It broke.\n  .* Do this.\n  .* Or that.$")
})

test_that("a missing app folder names the folder it looked in, and close names", {
  root <- withr::local_tempdir()
  new_app(file.path(root, "myapp"))
  withr::local_dir(root)
  expect_error(locate_app_dir("myap"), "Did you mean ./myapp", class = "shinystatic_error")
  expect_error(locate_app_dir("zzz"), "There is no folder zzz", class = "shinystatic_error")
  # app.R stands for its folder.
  expect_equal(locate_app_dir("myapp/app.R"), normalizePath("myapp"))
  writeLines("x", "notes.txt")
  expect_error(locate_app_dir("notes.txt"), "is a file, not an app folder", class = "shinystatic_error")
})

test_that("a folder with no app points at the apps inside it", {
  root <- withr::local_tempdir()
  new_app(file.path(root, "inst", "app"))
  expect_error(check_app_files(root, "pkg"), "Found a Shiny app in pkg/inst/app", class = "shinystatic_error")
  empty <- withr::local_tempdir()
  expect_error(check_app_files(empty, "empty"), "has no app.R", class = "shinystatic_error")
  expect_silent(check_app_files(file.path(root, "inst", "app")))
})

test_that("invalid YAML in _shinystatic.yml names the file and how to look for the mistake", {
  f <- withr::local_tempfile(fileext = ".yml")
  writeLines(c("files:", "  serve: [data/**"), f)
  expect_error(read_app_config(f), "is not valid YAML: .*line", class = "shinystatic_error")
  writeLines("just a string", f)
  expect_error(read_app_config(f), "key: value", class = "shinystatic_error")
  writeLines("", f)
  expect_equal(read_app_config(f), list())
})

test_that("unknown settings are reported with the setting that was probably meant", {
  x <- list(titel = "A", serve = list("data/**"), files = list(serv = list("x"), hints = "y"),
            runtimes = list(rjava = list(), Python = list()), port = list(prebuild = "a.R"))
  p <- check_app_config(x, "app/_shinystatic.yml")
  reasons <- vapply(p, `[[`, "", "reason")
  fixes <- vapply(p, function(x) x$fix, "")
  expect_true(all(vapply(p, `[[`, "", "severity") == "warn"))
  expect_equal(length(p), 6)
  expect_equal(fixes[grepl("`titel:`", reasons)], "Did you mean `title:`?")
  expect_equal(fixes[grepl("^`serve:`", reasons)], "Put it under `files:`, indented.")
  expect_equal(fixes[grepl("`files: serv:`", reasons)], "Did you mean `files: serve:`?")
  expect_equal(fixes[grepl("`files: hints:`", reasons)], "Put it under `port:`, indented.")
  expect_match(fixes[grepl("runtimes: rjava", reasons)], "did you mean `rJava:`")
  expect_match(fixes[grepl("runtimes: Python", reasons)], "The runtimes are rJava")
  expect_length(check_app_config(list(id = "a", files = list(serve = "x"), trace = FALSE)), 0)
})

test_that("settings problems are reported with the app's and turn `runs` into a warning", {
  res <- with_config_problems(list(status = "runs", problems = list()), list(list(severity = "warn", id = "x", reason = "y")))
  expect_equal(res$status, "runs-with-warnings")
  expect_length(res$problems, 1)
  expect_equal(with_config_problems(list(status = "blocked"), list(list(severity = "warn")))$status, "blocked")
})

test_that("app specs: repeated or clashing apps are refused with the way out", {
  root <- withr::local_tempdir()
  withr::local_dir(root)
  new_app("a/shared")
  new_app("b/shared")
  expect_error(app_specs(c("a/shared", "a/shared")), "listed more than once", class = "shinystatic_error")
  expect_error(app_specs(c("a/shared", "b/shared")), "id: shared-2", class = "shinystatic_error")
  expect_error(app_specs(character()), "No app folder given", class = "shinystatic_error")
  new_app("bad", "id: My App")
  expect_error(app_spec("bad"), "for example `id: my-app`", class = "shinystatic_error")
  new_app("typo", c("files:", "  serv: [x]"))
  s <- app_spec("typo/app.R")
  expect_equal(s$given, "typo")
  expect_length(s$problems, 1)
})

test_that("hints are written as R calls, or as commands under the CLI", {
  withr::local_options(shinystatic.cli = NULL)
  expect_equal(cmd_hint("export", "myapp", "site"), 'shinystatic::export("myapp", dest = "site")')
  expect_equal(cmd_hint("export", c("a", "b"), "site"), 'shinystatic::export(c("a", "b"), dest = "site")')
  expect_equal(cmd_hint("serve", dest = "site"), 'shinystatic::serve("site")')
  expect_equal(cmd_hint("doctor"), "shinystatic::doctor()")
  withr::local_options(shinystatic.cli = TRUE)
  # Quoted for the platform's shell: 'my app' on Unix, "my app" on Windows.
  expect_equal(cmd_hint("export", c("a", "my app"), "site"), paste("shinystatic export a", shQuote("my app"), "-o site"))
  expect_equal(cmd_hint("doctor"), "shinystatic doctor")
})

test_that("every blocking hazard says what to do", {
  h <- read_hazards()
  no_fix <- c(
    names(Filter(function(x) x$severity == "block" && is.null(x$fix), h$packages)),
    vapply(Filter(function(x) x$severity == "block" && is.null(x$fix), h$patterns), `[[`, "", "id")
  )
  # reticulate and V8 are run on their shims automatically: nothing to do.
  expect_setequal(no_fix, c("reticulate", "V8"))
})

test_that("problems are printed with their fix, and notes without", {
  res <- list(problems = list(
    list(severity = "block", id = "a", reason = "Broken.", detail = "app.R:1", fix = c("Fix one.", "Fix two.")),
    list(severity = "info", id = "b", reason = "A note", fix = "Not shown.")
  ))
  out <- cli::cli_fmt(log_problems(res))
  expect_true(any(grepl("Broken: app.R:1", out, fixed = TRUE)))
  expect_true(any(grepl("Fix one.", out, fixed = TRUE)))
  expect_true(any(grepl("Fix two.", out, fixed = TRUE)))
  expect_false(any(grepl("Not shown.", out, fixed = TRUE)))
})

test_that("a package with no WebAssembly build gets a fix that fits why", {
  m <- list(package = "pkg", chain = "pkg")
  expect_match(missing_fix(m, "it has compiled code, and building it for WebAssembly needs Docker, which is not running"), "Start Docker")
  expect_match(missing_fix(m, "it has compiled code, and x; an export builds it for WebAssembly with rwasm in Docker"), "Docker is running")
  expect_match(missing_fix(list(package = "c", chain = c("a", "b", "c")), "other"), "b needs it.*replace a")
})

test_that("next steps name the blocked apps, or the command to run next", {
  withr::local_options(shinystatic.cli = TRUE)
  out <- cli::cli_fmt(next_steps(list(a = list(status = "blocked"), b = list(status = "runs")), "assess", c("x/a", "x/b")))
  expect_true(any(grepl("a is blocked", out)))
  expect_true(any(grepl("shinystatic assess x/a x/b", out, fixed = TRUE)))
  expect_true(any(grepl("shinystatic export x/b -o site", out, fixed = TRUE)))
  out <- cli::cli_fmt(next_steps(list(a = list(status = "runs")), "export", "a", "site"))
  expect_true(any(grepl("shinystatic serve site", out, fixed = TRUE)))
})

test_that("serve() says how to make a site, and refuses a port in use with another to try", {
  withr::local_options(shinystatic.cli = NULL)
  expect_error(serve(file.path(tempdir(), "no-such-site")), "Export an app into it first", class = "shinystatic_error")
  site <- withr::local_tempdir()
  writeLines("<!doctype html>", file.path(site, "index.html"))
  port <- httpuv::randomPort()
  s <- httpuv::startServer("127.0.0.1", port, list(call = function(req) list(status = 200L, headers = list(), body = "")))
  on.exit(httpuv::stopServer(s), add = TRUE)
  expect_error(suppressMessages(serve(site, port = port)), sprintf("port = %d", port + 1L), class = "shinystatic_error")
})
