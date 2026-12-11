# R data files that need a package to load.
#
# readRDS() and load() restore some objects through a package: ALTREP vectors
# (arrow reads columns as arrow::array_*_vector, and saveRDS() keeps them so),
# and functions, R6 objects or anything else whose environment is a package's
# namespace. Each loads that package. In the browser, a package the app does
# not ship is not there: an ALTREP vector then comes back empty, with only a
# warning, so the app runs on empty data; a namespace reference fails.
#
# Each shipped .rds, .rda and .RData file is read in a separate R (one for all
# the files, unloading what each one loaded before the next), and the
# namespaces that reading loads are the packages it needs.

R_DATA_FILE <- "\\.(rds|rda|rdata)$"

# The packages each file needs to load: a named list, file -> character().
# Files over `max_mib` are not read (and not listed).
data_file_packages <- function(files, max_mib = 200) {
  files <- files[grepl(R_DATA_FILE, files, ignore.case = TRUE) & file.exists(files)]
  sizes <- file.size(files)
  files <- files[sizes > 0 & sizes <= max_mib * 1024^2]
  if (!length(files)) return(list())
  list_file <- tempfile(fileext = ".txt")
  out_file <- tempfile(fileext = ".txt")
  script <- tempfile(fileext = ".R")
  on.exit(unlink(c(list_file, out_file, script)), add = TRUE)
  writeLines(files, list_file, useBytes = TRUE)
  writeLines(c(
    "args <- commandArgs(TRUE)",
    "files <- readLines(args[1])",
    "res <- vapply(files, function(f) {",
    "  before <- loadedNamespaces()",
    "  missing <- character()",
    "  withCallingHandlers(",
    "    tryCatch(",
    "      if (grepl('\\\\.rds$', f, ignore.case = TRUE)) readRDS(f) else load(f, envir = new.env()),",
    "      error = function(e) NULL",
    "    ),",
    "    warning = function(w) {",
    "      # An ALTREP class whose package is not installed here either.",
    "      m <- regmatches(conditionMessage(w), regexec(\"from package '([^']+)'\", conditionMessage(w)))[[1]]",
    "      if (length(m)) missing <<- c(missing, m[2])",
    "      invokeRestart('muffleWarning')",
    "    }",
    "  )",
    "  added <- setdiff(loadedNamespaces(), before)",
    "  # Unload them again, so the next file is judged on its own: a namespace",
    "  # still loaded would not show up as needed by a later file.",
    "  gc()",
    "  left <- added",
    "  repeat {",
    "    gone <- vapply(left, function(ns) !inherits(try(unloadNamespace(ns), silent = TRUE), 'try-error'), logical(1))",
    "    if (!any(gone)) break",
    "    left <- left[!gone]",
    "    if (!length(left)) break",
    "  }",
    "  paste(unique(c(added, missing)), collapse = ',')",
    "}, '')",
    "writeLines(res, args[2])"
  ), script)
  # R_LIBS is set with with_envvar(), not system2(env =): that puts
  # NAME=value before the command, which only Unix shells understand, so on
  # Windows the child never ran and every file looked fine.
  status <- withr::with_envvar(
    c(R_LIBS = paste(c(project_lib(), .libPaths()), collapse = .Platform$path.sep)),
    suppressWarnings(system2(
      file.path(R.home("bin"), "Rscript"), c("--vanilla", shQuote(script), shQuote(list_file), shQuote(out_file)),
      stdout = FALSE, stderr = FALSE
    ))
  )
  if (!identical(as.integer(status), 0L) || !file.exists(out_file)) return(list())
  got <- readLines(out_file)
  if (length(got) != length(files)) return(list())
  stats::setNames(lapply(strsplit(got, ",", fixed = TRUE), function(x) x[nzchar(x)]), files)
}

# Problems for shipped R data files that need a package the browser will not
# have. `files`: data path as the app sees it -> file on disk.
data_file_problems <- function(files, available) {
  if (!length(files)) return(list())
  needs <- data_file_packages(unname(files))
  shown <- stats::setNames(names(files), unname(files))
  problems <- list()
  for (f in names(needs)) {
    lacking <- top_level_packages(setdiff(needs[[f]], available))
    if (!length(lacking)) next
    hint <- if ("arrow" %in% lacking) {
      paste0("arrow keeps the columns it reads as ALTREP vectors, and saveRDS() saves them so; ",
             "read the data with options(arrow.use_altrep = FALSE) set, then save it again")
    } else {
      "Save the data without references to the package, or make the app use it so it is shipped"
    }
    problems[[length(problems) + 1]] <- list(
      severity = "block", id = paste0("data:needs-package:", shown[[f]]),
      reason = sprintf("%s needs %s to load, which the app will not have in the browser: its data would load empty or fail",
                       shown[[f]], paste(lacking, collapse = ", ")),
      detail = hint
    )
  }
  problems
}

# Of a set of packages, those no other one in the set depends on: arrow, not
# arrow and the bit64 and assertthat it loads with it. The whole set when
# their dependencies can't be read.
top_level_packages <- function(pkgs) {
  if (length(pkgs) < 2) return(pkgs)
  deps <- tryCatch(
    tools::package_dependencies(pkgs, db = utils::installed.packages(lib.loc = c(project_lib(), .libPaths())),
                                which = c("Depends", "Imports", "LinkingTo"), recursive = TRUE),
    error = function(e) NULL
  )
  if (is.null(deps)) return(pkgs)
  below <- unique(unlist(deps))
  top <- setdiff(pkgs, below)
  if (length(top)) top else pkgs
}
