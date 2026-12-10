# Shared helpers: where things are, config, logging, JSON output.
#
# Three places, each overridable with an option (the gallery in this repo sets
# all three; a user running export() sets none):
#   resources  the shims, runtimes, hazards and defaults shipped in inst/
#              (option shinystatic.resources: a folder laid out like inst/)
#   work       stages, checkouts, caches, WebAssembly builds
#              (option shinystatic.workdir, or env SHINYSTATIC_WORKDIR;
#              default tools::R_user_dir("shinystatic", "cache"))
#   base       what relative paths in a config resolve against
#              (option shinystatic.base; default the working directory)
# and the library the apps' packages are installed into and read from (option
# shinystatic.lib; default <work>/lib). It is kept apart from the user's own
# library, and from rx's tool library, because the build installs into it and
# runs the apps natively against it alone (plus base R).

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

ss_resource <- function(...) {
  root <- getOption("shinystatic.resources")
  if (!is.null(root)) return(file.path(root, ...))
  p <- system.file(..., package = "shinystatic")
  if (nzchar(p)) p else file.path(system.file(package = "shinystatic"), ...)
}

ss_work <- function(...) {
  env <- Sys.getenv("SHINYSTATIC_WORKDIR")
  root <- getOption("shinystatic.workdir") %||% (if (nzchar(env)) env) %||% tools::R_user_dir("shinystatic", "cache")
  file.path(root, ...)
}

ss_base <- function() normalizePath(getOption("shinystatic.base") %||% getwd(), winslash = "/", mustWork = FALSE)

# Paths with forward slashes, as Windows also accepts.
fwd_slashes <- function(x) gsub("\\", "/", x, fixed = TRUE)

# A path as it may appear in text: with forward slashes and, on Windows, backslashes.
path_forms <- function(x) unique(c(fwd_slashes(x), gsub("/", "\\", fwd_slashes(x), fixed = TRUE)))

project_lib <- function() {
  lib <- getOption("shinystatic.lib") %||% ss_work("lib")
  if (!dir.exists(lib)) dir.create(lib, recursive = TRUE)
  lib
}

# Pinned versions and limits: inst/config.yml, then option shinystatic.config
# (a list, or a YAML file) on top. `export_dir` is where apps are exported.
read_config <- function() {
  cfg <- yaml::read_yaml(ss_resource("config.yml"))
  over <- getOption("shinystatic.config")
  if (is.character(over)) over <- yaml::read_yaml(over)
  if (length(over)) cfg <- utils::modifyList(cfg, over)
  cfg$export_dir <- resolve_path(cfg$export_dir %||% ss_work("site"))
  cfg
}

# Paths starting with ~ are expanded; relative ones resolve against ss_base().
resolve_path <- function(p) {
  if (is.null(p)) return(NULL)
  p <- path.expand(p)
  if (!grepl("^(/|[A-Za-z]:)", p)) p <- file.path(ss_base(), p)
  normalizePath(p, winslash = "/", mustWork = FALSE)
}

stage_dir <- function(id) ss_work("stage", id)

write_json_file <- function(x, file) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  jsonlite::write_json(x, file, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
  invisible(file)
}

read_json_file <- function(file) {
  if (!file.exists(file)) return(NULL)
  jsonlite::read_json(file, simplifyVector = FALSE)
}

# Messages are printed as they are: app text may hold `{` and `}`, which cli
# would otherwise read as glue.
log_step <- function(...) { msg <- paste0(...); cli::cli_alert_info("{msg}") }
log_ok <- function(...) { msg <- paste0(...); cli::cli_alert_success("{msg}") }
log_warn <- function(...) { msg <- paste0(...); cli::cli_alert_warning("{msg}") }
log_err <- function(...) { msg <- paste0(...); cli::cli_alert_danger("{msg}") }
# What to do about the problem just logged, indented under it.
log_fix <- function(...) { msg <- paste0("  ", cli::symbol$arrow_right, " ", ...); cli::cli_verbatim(msg) }

# Packages that ship with R itself (base priority). They are always present in webR,
# although some of them (tcltk, parallel forking) do not work there: hazards.yml covers those.
base_packages <- function() {
  rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))
}
