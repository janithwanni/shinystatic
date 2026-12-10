# Automatic hints: find packages an app loads indirectly by running it natively.
#
# shinylive bundles the packages renv::dependencies() finds in the app's code, plus
# their Depends and Imports. A package that only a dependency loads, from its
# Suggests (ggplot2's geom_smooth(method = "gam") needs mgcv, map_data() needs
# maps), is not bundled, so that part of the app fails or quietly goes missing in
# the browser.
#
# So the build starts the staged app natively with base::loadNamespace() traced,
# and drives it in headless Chrome (probe/trace-app.mjs): it waits until the app is
# idle and opens each tab. Every package R tried to load is recorded, including
# ones that are not installed, with how it was asked for:
#
#   used     pkg::fn(), library(), loadNamespace(), or rlang::check_installed(),
#            which is how a package says "I need this"
#   checked  only requireNamespace() / rlang::is_installed(): often just "is it
#            there?" (fs checks for tibble; shiny's plots check for ragg)
#
# Packages that are bundled already, built into webR, or listed under trace_ignore
# in hazards.yml are dropped. Used ones become hints. Checked ones get a second run
# with them hidden (loading them fails, as in the browser): a checked package is
# only a hint if the app then shows an error or message naming it.
#
# Hints use the same hidden block as `port: hints:`. Each round installs the new
# hints and traces again (up to 3 rounds), because a package that is missing
# natively stops the code that needed it, which can hide further loads. Code that
# only runs after a click (a download button, say) is not reached, so `port: hints:`
# is still there for those.

trace_runner <- function(stage, out, hide = character()) {
  c(
    sprintf(".libPaths(c(%s, .Library))", deparse(project_lib())),
    "port <- as.integer(commandArgs(trailingOnly = TRUE)[1])",
    sprintf(".gallery_hide <- %s", paste(deparse(as.character(hide)), collapse = "")),
    ".gallery_seen <- new.env()",
    ".gallery_record <- function(p) {",
    "  if (is.na(p)) return(invisible())",
    "  # Decide by the innermost frame that asked for a package, before this loadNamespace().",
    "  # Never let the bookkeeping break loading itself.",
    "  kind <- tryCatch({",
    "    fns <- vapply(sys.calls(), function(x) {",
    "      f <- x[[1]]",
    "      if (is.call(f)) f <- f[[length(f)]]",
    "      if (is.symbol(f) || is.character(f)) as.character(f) else ''",
    "    }, '')",
    "    w <- which(fns == 'loadNamespace')",
    "    outer <- if (length(w)) fns[seq_len(max(w) - 1)] else fns",
    "    marks <- outer[outer %in% c('requireNamespace', 'is_installed', 'check_installed', '::', ':::', 'library', 'require',",
    "                                'loadNamespace', 'getNamespace', 'asNamespace', 'attachNamespace')]",
    "    if (length(marks) && tail(marks, 1) %in% c('requireNamespace', 'is_installed') &&",
    "        !'check_installed' %in% tail(marks, 3)) 'checked' else 'used'",
    "  }, error = function(e) 'used')",
    "  if (!identical(.gallery_seen[[p]], 'used')) assign(p, kind, envir = .gallery_seen)",
    "  if (p %in% .gallery_hide) stop(sprintf('there is no package called %s', sQuote(p, FALSE)), call. = FALSE)",
    "}",
    "invisible(suppressMessages(trace('loadNamespace', print = FALSE, where = baseenv(), tracer = quote(",
    "  .gallery_record(tryCatch(as.character(package)[1], error = function(e) NA_character_))",
    "))))",
    ".gallery_save <- function() {",
    "  seen <- unlist(as.list(.gallery_seen))",
    sprintf("  writeLines(c(paste('A', names(seen), seen), paste('L', loadedNamespaces())), %s)", deparse(out)),
    "}",
    "options(shiny.launch.browser = FALSE)",
    "library(shiny)",
    sprintf("app <- shinyAppDir(%s)", deparse(stage)),
    "orig <- app$serverFuncSource",
    "app$serverFuncSource <- function() {",
    "  server <- orig()",
    "  function(input, output, session) {",
    "    session$onSessionEnded(function() { .gallery_save(); stopApp() })",
    "    args <- list(input = input, output = output, session = session)",
    "    fm <- names(formals(server))",
    "    if (!'...' %in% fm) args <- args[names(args) %in% fm]",
    "    do.call(server, args)",
    "  }",
    "}",
    "runApp(app, port = port, host = '127.0.0.1', launch.browser = FALSE)"
  )
}

# Returns list(ok, error, used, checked, loaded, complaints, required): `complaints`
# are the output errors and R messages that mention a package; `required` are the
# packages those messages say are needed. A failed run can still have
# a record (the session ended before the app settled), and it is used if so.
# The trace driver: inst/node/trace-app.mjs where playwright-core can be
# imported from it (a checkout with node_modules), otherwise a copy in the work
# folder, next to a playwright-core that npm installs there once. Returns
# list(path, why): path is NULL, and why says why, when it cannot run.
PLAYWRIGHT_CORE <- "1.65.2"
.trace <- new.env(parent = emptyenv())

trace_driver <- function() {
  if (!is.null(.trace$driver)) return(.trace$driver)
  found <- function(d) (.trace$driver <- list(path = d))
  none <- function(why) list(path = NULL, why = why)
  if (!nzchar(Sys.which("node"))) return(none("Node.js is not installed"))
  script <- ss_resource("node", "trace-app.mjs")
  can_import <- function(dir) {
    out <- suppressWarnings(withr::with_dir(dir, system2("node", c("--input-type=module", "-e",
      shQuote("await import('playwright-core')")), stdout = TRUE, stderr = TRUE)))
    is.null(attr(out, "status"))
  }
  if (can_import(dirname(script))) return(found(script))
  d <- ss_work("node")
  local <- file.path(d, "trace-app.mjs")
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(file.path(d, "node_modules", "playwright-core"))) {
    if (!nzchar(Sys.which("npm"))) return(none("npm is not installed"))
    log_step("Installing playwright-core ", PLAYWRIGHT_CORE, " for the native run (once, into ", d, ")")
    writeLines('{"private": true, "type": "module"}', file.path(d, "package.json"))
    out <- suppressWarnings(withr::with_dir(d, system2("npm", c("install", "--no-audit", "--no-fund",
      paste0("playwright-core@", PLAYWRIGHT_CORE)), stdout = TRUE, stderr = TRUE)))
    if (!is.null(attr(out, "status"))) return(none(paste(c("npm install playwright-core failed:", tail(out, 3)), collapse = "\n")))
  }
  file.copy(script, local, overwrite = TRUE)
  found(local)
}

trace_app_packages <- function(stage, hide = character(), timeout = 90) {
  driver <- trace_driver()
  if (is.null(driver$path)) {
    return(list(ok = FALSE, error = paste0("skipped: ", driver$why,
      " (the native run that finds packages loaded indirectly needs Node.js, npm and Google Chrome)"),
      used = character(), checked = character(), loaded = character(), complaints = character(), required = character()))
  }
  runner <- tempfile("trace-", fileext = ".R")
  out <- tempfile("trace-", fileext = ".txt")
  on.exit(unlink(c(runner, out)), add = TRUE)
  writeLines(trace_runner(normalizePath(stage), out, hide), runner)
  res <- suppressWarnings(system2("node", c(shQuote(driver$path), shQuote(runner), "--timeout", timeout),
                                  stdout = TRUE, stderr = TRUE))
  status <- tryCatch(jsonlite::fromJSON(tail(grep("^\\{", res, value = TRUE), 1)),
                     error = function(e) list(ok = FALSE, error = paste(c("the trace driver failed:", tail(res, 5)), collapse = "\n")))
  rec <- if (file.exists(out)) readLines(out, warn = FALSE) else character()
  a <- strsplit(sub("^A ", "", grep("^A ", rec, value = TRUE)), " ")
  # requireNamespace(quietly = FALSE) reports on itself ("Loading required namespace:
  # x", "Failed with error: 'there is no package called x'"). That is the check, not
  # the app failing, so those lines do not count.
  msgs <- grep("^(Loading required namespace|Failed with error:)", trimws(unlist(status$messages)), value = TRUE, invert = TRUE)
  complaints <- c(unlist(status$outputErrors), msgs)
  kinds <- stats::setNames(vapply(a, `[`, "", 2), vapply(a, `[`, "", 1))
  list(
    ok = isTRUE(status$ok) && length(rec) > 0,
    error = status$error %||% (if (!length(rec)) "no record was written"),
    used = names(kinds)[kinds == "used"],
    checked = names(kinds)[kinds == "checked"],
    loaded = sub("^L ", "", grep("^L ", rec, value = TRUE)),
    complaints = complaints,
    required = required_by_message(complaints)
  )
}

# Packages named in R's usual "you need this package" messages. rlang checks the
# disk before it loads anything, so a missing package never reaches loadNamespace()
# and only shows up in its message:
#   The package "maps" is required for `map_data()`.   (rlang::check_installed)
#   The packages "a" and "b" are required ...
#   there is no package called 'x'                      (library, loadNamespace)
#   Package "x" needed for this function to work.      (requireNamespace() + stop())
required_by_message <- function(texts) {
  q <- "[\"'\u2018\u2019\u201c\u201d`]"
  name <- "[A-Za-z][A-Za-z0-9.]*[A-Za-z0-9]"
  pats <- c(
    sprintf("[Tt]he packages? ((?:%s%s%s(?:,? and |, )?)+) (?:is|are) required", q, name, q),
    sprintf("there is no package called %s(%s)%s", q, name, q),
    sprintf("[Pp]ackages? %s(%s)%s (?:is )?(?:needed|required)", q, name, q)
  )
  found <- character()
  for (p in pats) {
    m <- regmatches(texts, regexec(p, texts, perl = TRUE))
    for (x in m) if (length(x) > 1) {
      quoted <- regmatches(x[2], gregexpr(sprintf("%s%s%s", q, name, q), x[2], perl = TRUE))[[1]]
      found <- c(found, if (length(quoted)) gsub(q, "", quoted, perl = TRUE) else x[2])
    }
  }
  unique(found)
}

# Does any text name the package as a whole word ("maps", not "heatmaps")?
names_package <- function(pkg, texts) {
  if (!length(texts)) return(FALSE)
  any(grepl(sprintf("(^|[^A-Za-z0-9._])%s($|[^A-Za-z0-9._])", gsub(".", "\\.", pkg, fixed = TRUE)), texts, perl = TRUE))
}

# Packages that matter for the browser: not bundled, not built in, not ignored.
trace_candidates <- function(pkgs, bundled, builtin, hazards) {
  setdiff(unique(pkgs), c(bundled, builtin, base_packages(), names(hazards$trace_ignore %||% list())))
}

# Sorts needed packages into
#   hints     available as WebAssembly, so bundle them (minus ones another hint
#             pulls in anyway: mgcv brings nlme)
#   no_wasm   no WebAssembly build: whatever uses them will fail in the browser
#   blocked   a blocking hazard (hazards.yml); not bundled, only reported
sort_needed <- function(pkgs, db, builtin, hazards) {
  blocked <- pkgs[vapply(pkgs, function(p) identical(hazards$packages[[p]]$severity, "block"), logical(1))]
  pkgs <- setdiff(pkgs, blocked)
  hints <- pkgs[pkgs %in% rownames(db)]
  pulled <- unique(unlist(lapply(hints, function(p) setdiff(names(resolve_closure(p, db, builtin)), p))))
  list(hints = sort(setdiff(hints, pulled)), no_wasm = sort(setdiff(pkgs, rownames(db))), blocked = sort(blocked))
}

# Returns list(found = list(hints, no_wasm, blocked, optional, error, rounds),
# assessment = the assessment of the app with the hints added).
auto_hints <- function(app, staged, assessment, cfg, db, builtin, hazards, rounds = 3) {
  stage <- staged$stage
  manual <- unlist(app$port$hints)
  found <- list(hints = character(), no_wasm = character(), blocked = character(), optional = character())
  tested <- character()
  ignored_all <- character()
  error <- NULL
  n <- 0
  repeat {
    n <- n + 1
    bundled <- c(vapply(assessment$packages$closure, function(x) x$package, character(1)), found$hints)
    tr <- trace_app_packages(stage)
    if (!tr$ok) error <- tr$error
    used <- trace_candidates(c(tr$used, tr$required), bundled, builtin, hazards)
    ignored <- intersect(c(tr$used, tr$checked), names(hazards$trace_ignore %||% list()))
    checked <- setdiff(trace_candidates(tr$checked, bundled, builtin, hazards), c(used, tested))
    needed <- used
    ignored_all <- union(ignored_all, ignored)
    if (length(checked)) {
      # Second run with the checked packages hidden, as they would be in the browser.
      hidden <- trace_app_packages(stage, hide = checked)
      req <- checked[vapply(checked, names_package, logical(1), texts = setdiff(hidden$complaints, tr$complaints))]
      needed <- c(needed, req)
      found$optional <- sort(union(found$optional, setdiff(checked, req)))
      tested <- union(tested, checked)
    }
    # Packages that only came in as dependencies of an optional one (ragg brings
    # systemfonts) are not needed either.
    extra <- setdiff(union(found$optional, ignored_all), needed)
    pulled <- unique(unlist(lapply(extra, function(q) setdiff(names(resolve_closure(q, db, builtin)), q))))
    needed <- setdiff(needed, pulled)
    s <- sort_needed(needed, db, builtin, hazards)
    new <- setdiff(s$hints, found$hints)
    for (k in names(s)) found[[k]] <- sort(union(found[[k]], s[[k]]))
    found$optional <- sort(setdiff(found$optional, c(found$hints, found$no_wasm, found$blocked)))
    if (!length(new)) break
    log_step(app$id, ": loaded indirectly when run natively: ", paste(new, collapse = ", "))
    add_hint_block(stage, union(manual, found$hints),
                   why = "listed under port: hints: in _shinystatic.yml, or loaded indirectly when the app ran natively")
    assessment <- assess_app(app, staged, cfg, db, builtin, hazards)
    install_app_packages(assessment, builtin)
    if (n >= rounds) break
  }
  list(found = c(found, list(error = error, rounds = n)), assessment = assessment)
}

# Report entries for what auto_hints() found.
traced_problems <- function(found) {
  out <- list()
  add <- function(severity, id, reason, detail = NULL, fix = NULL) {
    out[[length(out) + 1]] <<- list(severity = severity, id = id, reason = reason, detail = detail, fix = fix)
  }
  if (length(found$hints)) {
    add("info", "trace:hints", sprintf("Loaded indirectly when the app ran natively, so bundled too: %s",
                                       paste(found$hints, collapse = ", ")))
  }
  for (p in found$no_wasm) {
    add("warn", paste0("trace:missing:", p),
        sprintf("The app loads %s when it runs natively, but there is no WebAssembly build of %s", p, p),
        "Whatever uses it will probably fail in the browser",
        sprintf("Find which part of the app uses %s (the trace runs it as a visitor would), and drop or replace that part with `port: overlay:`.", p))
  }
  for (p in found$blocked) {
    add("info", paste0("trace:hazard:", p),
        sprintf("The app loads %s when it runs natively; it does not work in the browser, so it is not bundled", p))
  }
  if (length(found$optional)) {
    add("info", "trace:optional",
        sprintf("Checked for but not needed (the app ran the same without them), so not bundled: %s",
                paste(found$optional, collapse = ", ")),
        "If part of the app does need one, list it under port: hints: in _shinystatic.yml")
  }
  if (!is.null(found$error)) {
    add("info", "trace:incomplete", "The native run used to find indirectly loaded packages did not finish cleanly", found$error,
        if (grepl("^skipped:", found$error)) c(
          sprintf("%s says which tools are missing. Without the native run, list packages the app loads only indirectly under `port: hints:` in _shinystatic.yml.", cmd_hint("doctor")),
          "To skip the native run on purpose, add `trace: false` to _shinystatic.yml."))
  }
  out
}
