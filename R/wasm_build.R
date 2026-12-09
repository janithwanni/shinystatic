# WebAssembly builds of packages with compiled code that have no build on
# repo.r-wasm.org or r-universe: your own unpublished packages, GitHub-only ones,
# or a CRAN release the WebAssembly repo has not caught up with.
#
# The package is built from its source with rwasm::build() inside the webR build
# image (config.yml: wasm_build: image:), which has emscripten and R built for the
# same webR version as the site. The result is checked (every libs/*.so must be a
# WebAssembly module), scrubbed of local paths like any shipped package, and cached
# in .gallery/wasm-builds/ under the source's content hash, so an unchanged package
# is never rebuilt. It is then shipped like a pure-R local build
# (ship_local_packages()).
#
# Builds only run during `gallery.R build` (option gallery.wasm_build); `assess`
# only reports what would be built.
#
# Verified 2026-12-05: ghcr.io/r-wasm/webr:v0.6.0 (R 4.6.0, rwasm 0.3.0.9000,
# emscripten 5.0.7) built a C package that webR 0.6.0 loaded and called. The image
# is amd64 only; on Apple silicon Docker runs it under emulation (about 40 s for a
# small package).

wasm_build_image <- function(cfg = read_config()) cfg$wasm_build$image %||% "ghcr.io/r-wasm/webr:v0.6.0"

docker_available <- function() {
  out <- suppressWarnings(system2("docker", c("version", "--format", "{{.Server.Version}}"), stdout = TRUE, stderr = TRUE))
  is.null(attr(out, "status")) && length(out) > 0 && grepl("^[0-9]", out[1])
}

# Where the source of an installed package comes from, read from what pak recorded:
#   list(kind = "local", path), list(kind = "github", repo, sha, subdir),
#   list(kind = "cran", name), or list(kind = "unknown", why).
package_source <- function(pkg) {
  path <- system.file(package = pkg, lib.loc = project_lib())
  if (!nzchar(path)) return(list(kind = "unknown", why = "it is not installed in the project library"))
  d <- read.dcf(file.path(path, "DESCRIPTION"))[1, ]
  get <- function(f) if (f %in% names(d)) unname(d[[f]]) else NA_character_
  ref <- get("RemotePkgRef")
  type <- get("RemoteType")
  if (!is.na(ref) && startsWith(ref, "local::")) {
    src <- sub("^local::", "", ref)
    if (!dir.exists(src)) return(list(kind = "unknown", why = sprintf("its source folder is gone (%s)", src)))
    return(list(kind = "local", path = normalizePath(src)))
  }
  if (identical(type, "github") && !is.na(get("RemoteSha"))) {
    return(list(kind = "github", repo = paste0(get("RemoteUsername"), "/", get("RemoteRepo")),
                sha = get("RemoteSha"), subdir = if (is.na(get("RemoteSubdir"))) NULL else get("RemoteSubdir")))
  }
  if (identical(type, "standard") || identical(get("Repository"), "CRAN")) return(list(kind = "cran", name = pkg))
  list(kind = "unknown", why = "pak recorded no source for it (install it with pak from a local folder, GitHub or CRAN)")
}

# A folder with the package's source, without git data or native build leftovers
# (an installed-from-source package leaves src/*.o and src/*.so behind, and
# emscripten's make would then skip compiling and ship the native library).
prepare_source <- function(src, pkg, dest) {
  root <- switch(src$kind,
    local = src$path,
    github = {
      checkout <- ss_work("src", paste0(gsub("/", "__", src$repo), "@", substr(src$sha, 1, 12)))
      if (!dir.exists(file.path(checkout, ".git"))) {
        unlink(checkout, recursive = TRUE)
        dir.create(dirname(checkout), recursive = TRUE, showWarnings = FALSE)
        run_git(c("clone", "--quiet", "--filter=blob:none", "--no-checkout", sprintf("https://github.com/%s.git", src$repo), checkout))
        run_git(c("-C", checkout, "checkout", "--quiet", src$sha))
      }
      if (is.null(src$subdir)) checkout else file.path(checkout, src$subdir)
    },
    NULL
  )
  out <- file.path(dest, pkg)
  dir.create(out, recursive = TRUE)
  if (is.null(root)) return(invisible(NULL)) # cran: rwasm downloads the source itself
  files <- list.files(root, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  drop <- grepl("(^|/)\\.git(/|$)|(^|/)\\.Rproj\\.user/|(^|/)\\.Rhistory$|(^|/)\\.RData$", files) |
    grepl("^src/.*\\.(o|so|dll|dylib|a)$", files)
  for (f in files[!drop]) {
    dir.create(file.path(out, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(root, f), file.path(out, f), copy.date = TRUE)
  }
  invisible(out)
}

# A short hash of a source folder's contents (paths and file contents).
source_key <- function(dir) {
  files <- sort(list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE))
  sums <- unname(tools::md5sum(file.path(dir, files)))
  tmp <- tempfile()
  on.exit(unlink(tmp))
  writeLines(paste(files, sums), tmp)
  substr(unname(tools::md5sum(tmp)), 1, 12)
}

# The cached build for a package, if its source has not changed. Returns
# list(ok = TRUE, tgz, version) or list(ok = FALSE, why, can_build).
wasm_build_lookup <- function(pkg, cfg = read_config()) {
  src <- package_source(pkg)
  if (src$kind == "unknown") return(list(ok = FALSE, why = src$why, can_build = FALSE))
  key <- switch(src$kind,
    local = { tmp <- tempfile("src-"); on.exit(unlink(tmp, recursive = TRUE)); source_key(prepare_source(src, pkg, tmp)) },
    github = substr(src$sha, 1, 12),
    cran = as.character(utils::packageVersion(pkg, lib.loc = project_lib()))
  )
  image_tag <- gsub("[^A-Za-z0-9.]+", "-", sub("^.*:", "", wasm_build_image(cfg)))
  dir <- ss_work("wasm-builds", sprintf("%s_%s_%s", pkg, key, image_tag))
  tgz <- list.files(dir, pattern = sprintf("^%s_.*\\.tgz$", pkg), full.names = TRUE)
  if (length(tgz)) {
    return(list(ok = TRUE, tgz = tgz[1], version = sub(sprintf("^%s_(.*)\\.tgz$", pkg), "\\1", basename(tgz[1])), dir = dir, src = src))
  }
  list(ok = FALSE, why = "it has compiled code and has not been built for WebAssembly yet", can_build = TRUE, dir = dir, src = src)
}

# Builds the package in Docker if there is no cached build. Same return as
# wasm_build_lookup().
wasm_build_package <- function(pkg, cfg = read_config()) {
  hit <- wasm_build_lookup(pkg, cfg)
  if (hit$ok || !isTRUE(hit$can_build)) return(hit)
  if (!docker_available()) return(list(ok = FALSE, why = "it has compiled code, and building it for WebAssembly needs Docker, which is not running"))
  image <- wasm_build_image(cfg)
  log_step("Building ", pkg, " for WebAssembly with rwasm in ", image, " (Docker)")
  work <- tempfile("wasm-build-")
  dir.create(file.path(work, "out"), recursive = TRUE)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)
  prepare_source(hit$src, pkg, file.path(work, "src"))
  # The source is mounted at a neutral path, so no local path ends up in the build.
  ref <- if (hit$src$kind == "cran") pkg else sprintf("local::/src/%s", pkg)
  log <- suppressWarnings(system2("docker", c(
    "run", "--rm", "--platform", "linux/amd64",
    "-v", shQuote(paste0(file.path(work, "src"), ":/src:ro")),
    "-v", shQuote(paste0(file.path(work, "out"), ":/out")),
    image, "Rscript", "-e", shQuote(sprintf('rwasm::build("%s", out_dir = "/out", compress = FALSE)', ref))
  ), stdout = TRUE, stderr = TRUE))
  built <- list.files(file.path(work, "out"), pattern = sprintf("^%s_.*\\.tgz$", pkg), full.names = TRUE)
  if (!length(built)) {
    return(list(ok = FALSE, why = paste(c("the WebAssembly build failed:", tail(log, 8)), collapse = "\n")))
  }
  # Check, scrub and repack.
  x <- file.path(work, "x")
  utils::untar(built[1], exdir = x, tar = "internal")
  libs <- list.files(file.path(x, pkg, "libs"), pattern = "\\.so$", full.names = TRUE)
  not_wasm <- libs[vapply(libs, function(f) !identical(readBin(f, "raw", 4), as.raw(c(0x00, 0x61, 0x73, 0x6d))), logical(1))]
  if (length(not_wasm)) {
    return(list(ok = FALSE, why = paste("the build produced a library that is not WebAssembly:", paste(basename(not_wasm), collapse = ", "))))
  }
  scrub_package_dir(file.path(x, pkg))
  dir.create(hit$dir, recursive = TRUE, showWarnings = FALSE)
  tar_package_dir(x, pkg, file.path(hit$dir, basename(built[1])))
  writeLines(log, file.path(hit$dir, "build.log"))
  log_ok("Built ", basename(built[1]), " for WebAssembly")
  wasm_build_lookup(pkg, cfg)
}

# Packs <parent>/<pkg> into a .tgz the way R binary packages are packed.
tar_package_dir <- function(parent, pkg, dest) {
  old <- setwd(parent)
  on.exit(setwd(old), add = TRUE)
  # Large uids/gids (common on managed Macs) don't fit tar's octal field, so R
  # records the owner as "nobody". Ownership is irrelevant inside webR.
  withCallingHandlers(
    utils::tar(dest, files = pkg, compression = "gzip", tar = "internal"),
    warning = function(w) if (grepl("invalid (uid|gid) value", conditionMessage(w))) invokeRestart("muffleWarning")
  )
  invisible(dest)
}
