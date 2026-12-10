# WebAssembly builds from R-universe, for packages with compiled code that have
# no build on repo.r-wasm.org.
#
# R-universe builds every package in every universe for webR, including all of
# CRAN (cran.r-universe.dev). On 2026-12-10 it had 528 CRAN packages with
# compiled code that repo.r-wasm.org lacks. So before building a package in
# Docker (wasm_build.R), the build looks for it in:
#
#   1. the package's own universe, when pak installed it from GitHub
#      (https://<owner>.r-universe.dev);
#   2. the universes in config.yml (`universes:`), cran.r-universe.dev by default.
#
# A build is used only for the version installed in the project library (the app
# was written against that version), and only if its compiled code will load in
# this webR (wasm_check.R): a build made with another toolchain may need symbols
# webR lacks. So the build is downloaded (checked against its SHA256, kept in
# <workdir>/universe/) already when the app is assessed.

universe_repos <- function(pkg, cfg = read_config()) {
  path <- system.file(package = pkg, lib.loc = project_lib())
  own <- NULL
  if (nzchar(path)) {
    d <- read.dcf(file.path(path, "DESCRIPTION"))[1, ]
    if (identical(unname(d["RemoteType"]), "github") && !is.na(d["RemoteUsername"])) {
      own <- sprintf("https://%s.r-universe.dev", tolower(unname(d[["RemoteUsername"]])))
    }
  }
  unique(c(own, unlist(cfg$universes %||% "https://cran.r-universe.dev")))
}

# The universe's package index, cached like repo.r-wasm.org's. NULL when the
# universe does not exist or has no WebAssembly builds for webR's R version.
universe_index <- function(repo, cfg = read_config()) {
  tryCatch(
    suppressMessages(wasm_index(cfg, repo = repo, fields = "SHA256")),
    error = function(e) NULL
  )
}

# Where a WebAssembly build of `pkg` (at the installed version) can be had.
# Returns list(ok = TRUE, repo, url, version, sha256) or list(ok = FALSE, why).
universe_lookup <- function(pkg, cfg = read_config()) {
  path <- system.file(package = pkg, lib.loc = project_lib())
  if (!nzchar(path)) return(list(ok = FALSE, why = "it is not installed in the project library"))
  # As DESCRIPTION spells it (1.1-1); packageVersion() would say 1.1.1.
  version <- unname(read.dcf(file.path(path, "DESCRIPTION"), fields = "Version")[1, 1])
  others <- character()
  for (repo in universe_repos(pkg, cfg)) {
    db <- universe_index(repo, cfg)
    if (is.null(db) || !pkg %in% rownames(db)) next
    have <- unname(db[pkg, "Version"])
    if (package_version(have) != package_version(version)) {
      others <- c(others, sprintf("%s has %s", sub("^https://", "", repo), have))
      next
    }
    sha <- if ("SHA256" %in% colnames(db)) unname(db[pkg, "SHA256"]) else NA_character_
    return(list(ok = TRUE, repo = repo, version = have, sha256 = sha,
                url = sprintf("%s/%s_%s.tgz", wasm_contrib_url(repo, cfg$r_minor), pkg, have)))
  }
  list(ok = FALSE, why = if (length(others))
    sprintf("R-universe has no build of version %s (%s)", version, paste(others, collapse = ", "))
    else "R-universe has no WebAssembly build of it")
}

# Download (once) the build universe_lookup() found. Returns the local .tgz.
universe_download <- function(pkg, found, cfg = read_config()) {
  dest <- ss_work("universe", sprintf("%s_%s.tgz", pkg, found$version))
  if (file.exists(dest) && sha256_ok(dest, found$sha256)) return(dest)
  dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(dest, ".part")
  on.exit(unlink(tmp), add = TRUE)
  log_step("Downloading the WebAssembly build of ", pkg, " ", found$version, " from ", sub("^https://", "", found$repo))
  utils::download.file(found$url, tmp, mode = "wb", quiet = TRUE)
  if (!sha256_ok(tmp, found$sha256)) stop("The download of ", pkg, " from ", found$repo, " does not match its SHA256")
  file.rename(tmp, dest)
  dest
}

sha256_ok <- function(file, expected) {
  if (is.null(expected) || is.na(expected) || !nzchar(expected)) return(TRUE)
  identical(tolower(cli::hash_file_sha256(file)), tolower(expected))
}

# A usable R-universe build of `pkg`: list(ok = TRUE, tgz, repo, version) or
# list(ok = FALSE, why).
universe_build <- function(pkg, cfg = read_config()) {
  found <- universe_lookup(pkg, cfg)
  if (!found$ok) return(found)
  tgz <- tryCatch(universe_download(pkg, found, cfg), error = function(e) e)
  if (inherits(tgz, "error")) return(list(ok = FALSE, why = paste("its R-universe build could not be downloaded:", conditionMessage(tgz))))
  provided <- webr_provided_symbols(cfg)
  if (!is.null(provided)) {
    miss <- wasm_unresolved(tgz, provided)
    if (length(miss)) {
      return(list(ok = FALSE, why = sprintf("R-universe's build cannot load in webR: it needs %s, which nothing defines",
                                            paste(miss, collapse = "; "))))
    }
  }
  list(ok = TRUE, tgz = tgz, repo = found$repo, version = found$version)
}
