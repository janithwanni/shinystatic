# Works out how a function such as mypkg::run_app() starts its Shiny app, by calling
# it natively in a separate R process with shiny::runApp() and runGadget() replaced:
#
#   returns_app      it returns a shiny.appobj (golem style)       -> app.R calls it
#   app_dir          it calls runApp("<folder>")                    -> stage that folder
#   captured_object  it calls runApp(<app object>) or runGadget()   -> app.R with a capture shim
#   unknown          none of the above (detail says what happened)
#
# For an app object made by shinyAppDir(), `app_dir` is the folder it was made from
# (shiny keeps it in the environment of the object's onStart function).

classify_fn <- function(call, pkg, timeout = 60) {
  script <- tempfile(fileext = ".R")
  out <- tempfile(fileext = ".rds")
  on.exit(unlink(c(script, out)), add = TRUE)
  writeLines(c(
    sprintf(".libPaths(c(%s, .Library))", deparse(project_lib())),
    "captured <- NULL",
    "swap <- function(env, name, value) {",
    "  if (!exists(name, envir = env, inherits = FALSE)) return(invisible())",
    "  locked <- bindingIsLocked(name, env)",
    "  if (locked) unlockBinding(name, env)",
    "  assign(name, value, envir = env)",
    "  if (locked) lockBinding(name, env)",
    "}",
    "fake_run <- function(appDir = getwd(), ...) { captured <<- list(fn = 'runApp', arg = appDir); invisible(NULL) }",
    "fake_gadget <- function(app, server = NULL, ...) { captured <<- list(fn = 'runGadget', arg = app); invisible(NULL) }",
    "options(browser = function(...) invisible(NULL), shiny.launch.browser = FALSE)",
    sprintf("suppressPackageStartupMessages(library(%s))", pkg),
    sprintf("for (env in list(asNamespace('shiny'), parent.env(asNamespace('%s')))) {", pkg),
    "  swap(env, 'runApp', fake_run); swap(env, 'runGadget', fake_gadget)",
    "}",
    sprintf("value <- tryCatch(%s, error = function(e) structure(conditionMessage(e), class = 'call_error'))", call),
    "app_dir_of <- function(a) {",
    "  d <- tryCatch(get('appDir', envir = environment(a$onStart), inherits = FALSE), error = function(e) NULL)",
    "  if (is.character(d) && length(d) == 1 && dir.exists(d)) normalizePath(d) else NULL",
    "}",
    "res <- (if (inherits(value, 'shiny.appobj')) list(kind = 'returns_app', detail = 'returned a shiny.appobj', app_dir = app_dir_of(value))",
    "  else if (!is.null(captured) && is.character(captured$arg) && dir.exists(captured$arg))",
    "    list(kind = 'app_dir', app_dir = normalizePath(captured$arg), detail = paste(captured$fn, 'called with a folder'))",
    "  else if (!is.null(captured) && (inherits(captured$arg, 'shiny.appobj') || captured$fn == 'runGadget' || is.list(captured$arg)))",
    "    list(kind = 'captured_object', detail = paste(captured$fn, 'called with an app object'),",
    "         app_dir = if (inherits(captured$arg, 'shiny.appobj')) app_dir_of(captured$arg))",
    "  else if (inherits(value, 'call_error')) list(kind = 'unknown', detail = paste('error:', unclass(value)))",
    "  else list(kind = 'unknown', detail = paste('returned', class(value)[1], 'and did not call runApp/runGadget')))",
    sprintf("saveRDS(res, %s)", deparse(out))
  ), script)
  log <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script),
                                  stdout = TRUE, stderr = TRUE, timeout = timeout))
  if (!file.exists(out)) {
    return(list(kind = "unknown", detail = paste(c("classification failed:", tail(log, 5)), collapse = "\n")))
  }
  readRDS(out)
}
