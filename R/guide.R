# Guidance for people using shinystatic: errors that say what to do, checks of
# the app folder and its _shinystatic.yml before anything is built, the next
# command to run, and doctor(), which checks the tools the build uses.

# An error for the person running the build: what went wrong and, on its own
# line, what to do about it. No R call is shown: it would point inside
# shinystatic, not at anything the person can change.
ss_abort <- function(msg, fix = NULL) {
  text <- paste0(msg, if (length(fix)) paste0("\n", paste0("  ", cli::symbol$arrow_right, " ", fix, collapse = "\n")))
  stop(structure(class = c("shinystatic_error", "error", "condition"),
                 list(message = text, call = NULL, fix = fix)))
}

# A command as the person would type it: the command line when run through the
# CLI (exec/shinystatic.R sets the option), R otherwise.
cmd_hint <- function(cmd, apps = character(), dest = NULL) {
  apps <- as.character(apps)
  if (isTRUE(getOption("shinystatic.cli"))) {
    q <- ifelse(grepl("[[:space:]]", apps), shQuote(apps), apps)
    return(paste(c("shinystatic", cmd, q, if (!is.null(dest)) c("-o", dest)), collapse = " "))
  }
  args <- c(
    if (length(apps) == 1) deparse(apps) else if (length(apps)) paste(deparse(apps), collapse = ""),
    if (!is.null(dest)) paste0(if (length(apps)) "dest = ", deparse(dest))
  )
  sprintf("shinystatic::%s(%s)", cmd, paste(args, collapse = ", "))
}

# The app folder `dir` names, checked before anything is staged. Accepts the
# path of app.R, ui.R or server.R for its folder. `has_source`: the app's
# _shinystatic.yml says where its code comes from, so the folder itself need
# not hold an app.
locate_app_dir <- function(dir) {
  given <- dir
  dir <- path.expand(dir)
  if (file.exists(dir) && !dir.exists(dir)) {
    if (basename(dir) %in% c("app.R", "ui.R", "server.R")) return(normalizePath(dirname(dir)))
    ss_abort(sprintf("%s is a file, not an app folder.", given),
             "Give the folder that holds app.R (or ui.R and server.R).")
  }
  if (!dir.exists(dir)) {
    parent <- dirname(dir)
    near <- if (dir.exists(parent)) {
      others <- basename(list.dirs(parent, recursive = FALSE))
      others[utils::adist(tolower(basename(dir)), tolower(others))[1, ] <= 2]
    } else character()
    ss_abort(sprintf("There is no folder %s (looked in %s).", given, normalizePath(parent, mustWork = FALSE)),
             if (length(near)) sprintf("Did you mean %s?", paste(file.path(dirname(given), near), collapse = " or "))
             else "Give the path to the app's folder, relative to the current folder or absolute.")
  }
  normalizePath(dir)
}

# Raises an error when `dir` holds no app, naming any app folders found inside it.
check_app_files <- function(dir, given = dir) {
  if (is_app_dir(dir)) return(invisible(dir))
  found <- find_app_dirs(dir)
  ss_abort(sprintf("%s has no app.R (or ui.R and server.R).", given), c(
    if (length(found)) sprintf("Found a Shiny app in %s. Give that folder instead.",
                               paste(c(utils::head(file.path(given, found), 5), if (length(found) > 5) "..."), collapse = ", "))
    else "shinystatic exports a Shiny app's folder: one with app.R, or with ui.R and server.R.",
    if (file.exists(file.path(dir, "DESCRIPTION")) && !length(found))
      "This folder is an R package. If the app is a function in it (run_app(), say), put the app.R that calls it in a folder of its own."
  ))
}

# Folders under `dir`, up to three levels down, that hold an app.
find_app_dirs <- function(dir, depth = 3) {
  files <- list.files(dir, pattern = "^(app|server)\\.R$", recursive = TRUE)
  files <- files[!grepl("(^|/)(renv|node_modules|\\.git|packrat|tests?)/", files)]
  files <- files[lengths(strsplit(files, "/")) <= depth + 1]
  d <- unique(dirname(files))
  d[vapply(d, function(x) is_app_dir(file.path(dir, x)), logical(1))]
}

# The keys _shinystatic.yml can have, by section (`top`: the top level).
APP_CONFIG_KEYS <- list(
  top = c("id", "title", "install", "files", "runtimes", "port", "trace", "source"),
  files = c("include", "exclude", "serve", "mount", "placeholder"),
  port = c("prebuild", "overlay", "hints")
)

# Reads an app's _shinystatic.yml, with errors that name the file.
read_app_config <- function(file) {
  if (!file.exists(file)) return(list())
  x <- tryCatch(yaml::read_yaml(file), error = function(e) {
    msg <- sub("^\\([^)]*\\)\\s*", "", conditionMessage(e))
    ss_abort(sprintf("%s is not valid YAML: %s", file, msg),
             "Check the lines it names: YAML needs spaces (not tabs) for indentation, and matched [ ] and { }.")
  })
  if (is.null(x)) return(list())
  if (!is.list(x) || is.null(names(x))) {
    ss_abort(sprintf("%s should hold settings as `key: value` lines.", file),
             "For example: `title: My app`. Every setting is optional; delete the file if the app needs none.")
  }
  x
}

# Keys in an app's settings that shinystatic does not know, which it would
# otherwise ignore without a word. Returns one problem (a warning) per key.
check_app_config <- function(x, file = "_shinystatic.yml") {
  out <- list()
  all_keys <- unlist(APP_CONFIG_KEYS, use.names = FALSE)
  home <- function(k) names(Filter(function(v) k %in% v, APP_CONFIG_KEYS))
  for (section in names(APP_CONFIG_KEYS)) {
    nested <- section != "top"
    node <- if (nested) x[[section]] else x
    if (!is.list(node) || is.null(names(node))) next
    known <- APP_CONFIG_KEYS[[section]]
    for (k in setdiff(names(node), known)) {
      where <- if (nested) sprintf("`%s: %s:`", section, k) else sprintf("`%s:`", k)
      # A key that belongs in another section (serve: at the top level), or a typo.
      elsewhere <- setdiff(home(k), c(section, "top"))
      dist <- utils::adist(tolower(k), known)[1, ]
      fix <- if (length(elsewhere)) {
        sprintf("Put it under `%s:`, indented.", elsewhere[1])
      } else if (length(known) && min(dist) <= 2) {
        sprintf("Did you mean `%s%s:`?", if (nested) paste0(section, ": ") else "", known[which.min(dist)])
      } else {
        sprintf("Known settings%s: %s.", if (nested) sprintf(" under `%s:`", section) else "",
                paste(known, collapse = ", "))
      }
      out[[length(out) + 1]] <- list(severity = "warn", id = paste0("config:unknown:", section, ":", k),
                                     reason = sprintf("%s in %s is not a shinystatic setting, so it is ignored", where, file),
                                     fix = fix)
    }
  }
  if (!is.null(x$runtimes) && is.list(x$runtimes) && !is.null(names(x$runtimes))) {
    for (k in setdiff(names(x$runtimes), names(SHIM_BACKENDS))) {
      near <- names(SHIM_BACKENDS)[tolower(names(SHIM_BACKENDS)) == tolower(k)]
      out[[length(out) + 1]] <- list(severity = "warn", id = paste0("config:runtime:", k),
        reason = sprintf("`runtimes: %s:` in %s: shinystatic has no runtime for %s", k, file, k),
        fix = if (length(near)) sprintf("Names are case-sensitive: did you mean `%s:`?", near)
              else sprintf("The runtimes are %s; most apps need no `runtimes:` at all, as they are found from the code.",
                           paste(names(SHIM_BACKENDS), collapse = ", ")))
    }
  }
  out
}

# Adds the problems found in an app's settings to its build result.
with_config_problems <- function(res, problems) {
  if (!length(problems)) return(res)
  res$problems <- c(problems, res$problems)
  if (identical(res$status, "runs")) res$status <- "runs-with-warnings"
  res
}

# What to do next, after assess() or export().
next_steps <- function(results, cmd, apps, dest = NULL) {
  status <- vapply(results, function(r) r$status %||% "blocked", character(1))
  blocked <- names(results)[status == "blocked"]
  cli::cli_h2("Next")
  if (length(blocked)) {
    msg <- sprintf("%s %s blocked. Each %s problem above is followed by a %s line saying what to do. Then run %s again.",
                   paste(blocked, collapse = ", "), if (length(blocked) == 1) "is" else "are",
                   cli::symbol$cross, cli::symbol$arrow_right, cmd_hint(cmd, apps, dest))
    log_err(msg)
    log_step("If a tool seems to be missing, ", cmd_hint("doctor"), " checks the ones the build uses.")
  }
  ok <- setdiff(names(results), blocked)
  if (!length(ok)) return(invisible())
  if (cmd == "assess") {
    ok_apps <- apps[match(ok, names(results))]
    log_ok(sprintf("Export %s with %s", paste(ok, collapse = ", "), cmd_hint("export", ok_apps, "site")))
  } else {
    log_ok(sprintf("Preview the site with %s, then upload the %s folder to any static host (GitHub Pages, Netlify, Cloudflare Pages, S3).",
                   cmd_hint("serve", dest), dest))
    log_step("Opening index.html from disk does not work: shinylive needs https or localhost.")
  }
  invisible()
}

#' Check the tools shinystatic uses
#'
#' Checks what the build needs and what it uses when it is there: the R
#' version, network access to webR's package repository, git, Node.js, npm and
#' Google Chrome (for the native run that finds packages an app loads
#' indirectly), and Docker (for packages with compiled code that have no
#' WebAssembly build). Each missing tool is reported with what it is for and
#' how to get it.
#'
#' @return A data frame of the checks, invisibly: `check`, `status` (`"ok"`,
#'   `"optional"` for an optional tool that is missing, or `"missing"` for a
#'   required one), `detail` and `fix`.
#' @export
doctor <- function() {
  cfg <- read_config()
  rows <- list()
  add <- function(check, status, detail, fix = NA_character_) {
    rows[[length(rows) + 1]] <<- data.frame(check = check, status = status, detail = detail, fix = fix)
  }
  have <- function(x) nzchar(Sys.which(x))

  r <- getRversion()
  r_minor <- paste(r$major, r$minor, sep = ".")
  if (r < "4.2") {
    add("R", "missing", sprintf("R %s; shinystatic needs R 4.2 or later", r), "Install a newer R from https://cloud.r-project.org.")
  } else if (package_version(r_minor) > package_version(cfg$r_minor)) {
    add("R", "ok", sprintf("R %s. The page runs webR's R %s. A package built under your newer R may call functions webR's R lacks; the export warns when it ships one.", r, cfg$r_minor))
  } else {
    add("R", "ok", sprintf("R %s (the page runs webR's R %s)", r, cfg$r_minor))
  }

  online <- tryCatch({
    withr::with_options(list(timeout = 10), {
      con <- url(paste0(wasm_contrib_url(cfg$wasm_repo, cfg$r_minor), "/PACKAGES"))
      on.exit(close(con))
      length(readLines(con, n = 1, warn = FALSE)) > 0
    })
  }, error = function(e) FALSE, warning = function(w) FALSE)
  if (online) add("webR packages", "ok", sprintf("%s is reachable", sub("^https://", "", cfg$wasm_repo)))
  else add("webR packages", "missing", sprintf("Could not reach %s", cfg$wasm_repo),
           "The build downloads webR's package list and shinylive from the internet: check the connection or proxy settings.")

  work <- ss_work()
  writable <- tryCatch({ dir.create(work, recursive = TRUE, showWarnings = FALSE); file.access(work, 2) == 0 }, error = function(e) FALSE)
  if (writable) add("Work folder", "ok", work)
  else add("Work folder", "missing", sprintf("%s is not writable", work),
           "Point the build at another folder: Sys.setenv(SHINYSTATIC_WORKDIR = \"...\") or options(shinystatic.workdir = \"...\").")

  if (have("git")) add("git", "ok", "Inside a git repository, only the files git would commit are shipped")
  else add("git", "optional", "Not found. Without it, every file in the app's folder is shipped (secrets files excepted).",
           "Install git (https://git-scm.com), or list what to ship under `files: include:`.")

  trace_fix <- "Without it, packages the app loads only indirectly are not found: list them under `port: hints:` in _shinystatic.yml."
  if (have("node")) add("Node.js", "ok", trimws(system2("node", "--version", stdout = TRUE, stderr = TRUE)[1]))
  else add("Node.js", "optional", "Not found. It runs the app once natively to find packages it loads indirectly.",
           paste("Install Node.js (https://nodejs.org).", trace_fix))
  if (have("npm")) add("npm", "ok", "Found")
  else add("npm", "optional", "Not found. It installs playwright-core once, for the native run.",
           paste("npm comes with Node.js (https://nodejs.org).", trace_fix))
  chrome <- find_chrome()
  if (nzchar(chrome)) add("Google Chrome", "ok", chrome)
  else add("Google Chrome", "optional", "Not found. The native run drives the app in headless Chrome.",
           paste("Install Google Chrome (https://www.google.com/chrome).", trace_fix))

  if (!have("docker")) {
    add("Docker", "optional", "Not found. Only needed for packages with compiled code that have no WebAssembly build anywhere.",
        "Install Docker Desktop (https://www.docker.com) if assess says a package needs building.")
  } else if (!docker_available()) {
    add("Docker", "optional", "Installed, but not running.", "Start Docker Desktop (or the Docker service) before an export that builds packages.")
  } else {
    add("Docker", "ok", "Running")
  }

  out <- do.call(rbind, rows)
  cli::cli_h2("shinystatic doctor")
  for (i in seq_len(nrow(out))) {
    msg <- paste0(out$check[i], ": ", out$detail[i])
    switch(out$status[i], ok = log_ok(msg), optional = log_warn(msg), log_err(msg))
    if (!is.na(out$fix[i])) log_fix(out$fix[i])
  }
  cli::cli_h2("Summary")
  if (any(out$status == "missing")) {
    log_err("Fix the ", cli::symbol$cross, " items above before exporting.")
  } else {
    log_ok("Ready to export.", if (any(out$status == "optional")) " Tools marked ! are optional: the build works without them, with the limits given.")
  }
  invisible(out)
}

# Google Chrome where playwright's "chrome" channel looks for it.
find_chrome <- function() {
  paths <- switch(Sys.info()[["sysname"]],
    Darwin = c("/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
               path.expand("~/Applications/Google Chrome.app/Contents/MacOS/Google Chrome")),
    Windows = file.path(c(Sys.getenv("PROGRAMFILES"), Sys.getenv("PROGRAMFILES(X86)"), Sys.getenv("LOCALAPPDATA")),
                        "Google", "Chrome", "Application", "chrome.exe"),
    c(Sys.which(c("google-chrome", "google-chrome-stable")), "/opt/google/chrome/chrome")
  )
  hit <- paths[nzchar(paths) & file.exists(paths)]
  if (length(hit)) hit[1] else ""
}
