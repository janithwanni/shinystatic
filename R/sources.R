# Staging: every source in gallery.yml becomes a plain app directory in
# .gallery/stage/<id>/ that shinylive::export() can take.
#
#   local       a folder with app.R, or ui.R + server.R
#   github      a repo at a pinned ref (resolved to a commit SHA), optional subdir
#   package_dir a folder installed with a package, e.g. system.file("app", package = "x")
#   function    a call such as mypkg::run_app(); see classify_fn.R

# Never shipped, whatever git or gallery.yml say: everything in an app folder ends
# up in the public app.json. Matched against paths relative to the app folder.
NEVER_SHIP <- c(
  secrets = "(^|/)(\\.Renviron|\\.env(\\.[^/]*)?|\\.Rprofile|\\.httr-oauth|\\.netrc|\\.pgpass|\\.my\\.cnf)$",
  secrets = "(^|/)\\.secrets?(/|$)|(^|/)secrets?\\.(ya?ml|json|R|txt)$|(^|/)credentials[^/]*\\.json$|(^|/)service[-_]account[^/]*\\.json$",
  secrets = "\\.(pem|key|p12|pfx)$|(^|/)id_(rsa|ed25519|ecdsa)",
  session = "(^|/)(\\.RData|\\.Rhistory|\\.Rapp\\.history|\\.DS_Store)$",
  tooling = "(^|/)(\\.git|\\.Rproj\\.user|rsconnect|renv|packrat|\\.quarto|\\.vscode|\\.idea)(/|$)|(^|/)renv\\.lock$|\\.Rproj$"
)

# The files of an app folder, relative to it. In a git work tree this is what git
# would commit (tracked plus untracked-but-not-ignored), so .gitignore'd caches,
# keys and outputs stay out; elsewhere it is every file.
app_files <- function(dir) {
  inside <- tryCatch(identical(run_git(c("-C", dir, "rev-parse", "--is-inside-work-tree")), "true"), error = function(e) FALSE)
  files <- if (inside) {
    out <- run_git(c("-C", dir, "-c", "core.quotepath=off", "ls-files", "--cached", "--others", "--exclude-standard", "."))
    f <- strsplit(out, "\n")[[1]]
    f[nzchar(f)]
  }
  # An app folder that is itself gitignored lists nothing: use every file.
  if (inside && !any(grepl("^(app|server)\\.R$", files))) {
    log_warn(dir, " is in a git repository but git does not list its app.R; copying every file")
    inside <- FALSE
  }
  if (!inside) files <- list.files(dir, recursive = TRUE, all.files = TRUE, no.. = TRUE)
  files <- unique(files[file.exists(file.path(dir, files)) & !dir.exists(file.path(dir, files))])
  attr(files, "git") <- inside
  files
}

# gallery.yml globs: * matches within a folder, ** across folders ("data/**").
# `files: placeholder:` files the app only checks for (file.exists()) and never
# reads in the browser: the OSM extract a routing graph was built from, say. Each
# is an empty file, written into the stage (so the native trace finds it too,
# rather than the app fetching the real one) and again at export.
write_placeholders <- function(dir, paths) {
  for (f in unlist(paths)) {
    dir.create(file.path(dir, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.create(file.path(dir, f))   # truncates: a placeholder is always empty
  }
  invisible(paths)
}

glob_match <- function(paths, globs) {
  if (!length(globs)) return(rep(FALSE, length(paths)))
  rx <- vapply(unlist(globs), function(g) {
    g <- gsub("([.+^$()|{}\\[\\]\\\\])", "\\\\\\1", g, perl = TRUE)
    g <- gsub("\\*\\*/?", "\001", g)
    g <- gsub("\\*", "[^/]*", g)
    g <- gsub("?", "[^/]", g, fixed = TRUE)
    g <- gsub("\001", ".*", g, fixed = TRUE)
    paste0("^", g, "(/.*)?$")
  }, character(1))
  Reduce(`|`, lapply(rx, function(r) grepl(r, paths, perl = TRUE)))
}

# Copies an app folder into the stage. `files` is the optional gallery.yml
# selection: list(include = globs, exclude = globs). Returns what was left out.
copy_app_dir <- function(from, to, files = NULL) {
  if (!dir.exists(from)) stop("App folder not found: ", from)
  unlink(to, recursive = TRUE)
  dir.create(to, recursive = TRUE)
  all <- app_files(from)
  never <- Reduce(`|`, lapply(NEVER_SHIP, function(r) grepl(r, all, perl = TRUE)))
  keep <- all[!never]
  if (length(files$include)) {
    entry <- grepl("^(app|ui|server|global)\\.R$", keep)
    keep <- keep[entry | glob_match(keep, files$include)]
  }
  excluded <- keep[glob_match(keep, files$exclude)]
  keep <- setdiff(keep, excluded)
  for (f in keep) {
    dir.create(file.path(to, dirname(f)), recursive = TRUE, showWarnings = FALSE)
    file.copy(file.path(from, f), file.path(to, f), copy.date = TRUE)
  }
  secrets <- all[Reduce(`|`, lapply(NEVER_SHIP[names(NEVER_SHIP) == "secrets"], function(r) grepl(r, all, perl = TRUE)))]
  invisible(list(files = length(keep), git = attr(all, "git"), secrets_skipped = secrets, excluded = excluded))
}

is_app_dir <- function(dir) {
  file.exists(file.path(dir, "app.R")) ||
    (file.exists(file.path(dir, "server.R")) && (file.exists(file.path(dir, "ui.R")) || dir.exists(file.path(dir, "www"))))
}

# Returns a list describing how the app was staged (recorded in the results).
stage_app <- function(app, cfg = read_config()) {
  src <- app$source %||% stop("App ", app$id, " has no source")
  # Extra packages to install before assessing, e.g. a GitHub-only dependency:
  #   install: [owner/pkg@v1.2, local::~/R/mypkg]
  # Pure-R ones without a WebAssembly build are then shipped as local builds.
  todo <- setdiff(resolve_install_refs(unlist(app$install)), .installed_this_run$refs)
  if (length(todo)) {
    log_step("Installing ", paste(todo, collapse = ", "), " into the project library")
    pak::pkg_install(todo, lib = project_lib(), ask = FALSE, upgrade = FALSE)
    .installed_this_run$refs <- c(.installed_this_run$refs, todo)
  }
  dest <- stage_dir(app$id)
  info <- switch(src$type %||% "",
    local = stage_local(src, dest, app$files),
    github = stage_github(src, dest, app$files),
    package_dir = stage_package_dir(src, dest, app$files),
    `function` = stage_function(src, dest, app$id, app$files),
    stop("Unknown source type for ", app$id, ": ", src$type %||% "(none)")
  )
  # `files: mount:` data comes from outside the stage (a gitignored cache, a
  # build output), so it is resolved against the app's own folder, not the stage.
  info$source_dir <- if (!is.null(info$path)) info$path else NULL
  info$mounts <- resolve_mounts(app$files$mount, info$source_dir)
  # `runtimes:` names the shims an app needs and the backend that carries each one;
  # resolved against shims/ and runtimes/ here, so assessment can report what is missing.
  info$runtimes <- resolve_runtimes(normalise_runtimes(app$runtimes))
  write_placeholders(dest, app$files$placeholder)
  apply_porting(app, dest)
  info$runtimes <- with_python_packages(info$runtimes, dest, cfg)
  if (!is_app_dir(dest)) stop("Staged app ", app$id, " has no app.R or ui.R/server.R")
  info$autofix <- apply_autofixes(dest)
  info$stage <- dest
  info
}

stage_local <- function(src, dest, files = NULL) {
  path <- resolve_path(src$path)
  copied <- copy_app_dir(path, dest, files)
  list(type = "local", path = path, copied = copied)
}

# Clones once per commit into .gallery/src and copies the subdir.
stage_github <- function(src, dest, files = NULL) {
  repo <- src$repo %||% stop("github source needs repo: owner/name")
  ref <- src$ref %||% "HEAD"
  url <- sprintf("https://github.com/%s.git", repo)
  sha <- resolve_git_ref(url, ref)
  checkout <- ss_work("src", paste0(gsub("/", "__", repo), "@", substr(sha, 1, 12)))
  if (!dir.exists(file.path(checkout, ".git"))) {
    unlink(checkout, recursive = TRUE)
    dir.create(dirname(checkout), recursive = TRUE, showWarnings = FALSE)
    run_git(c("clone", "--quiet", "--filter=blob:none", "--no-checkout", url, checkout))
    run_git(c("-C", checkout, "checkout", "--quiet", sha))
  }
  path <- if (is.null(src$subdir)) checkout else file.path(checkout, src$subdir)
  copied <- copy_app_dir(path, dest, files)
  list(type = "github", copied = copied, repo = repo, ref = ref, sha = sha, subdir = src$subdir)
}

resolve_git_ref <- function(url, ref) {
  if (grepl("^[0-9a-f]{40}$", ref)) return(ref)
  out <- run_git(c("ls-remote", url, ref, paste0("refs/heads/", ref), paste0("refs/tags/", ref, "^{}"), paste0("refs/tags/", ref)))
  lines <- strsplit(out, "\n")[[1]]
  lines <- lines[nzchar(lines)]
  if (!length(lines)) {
    if (grepl("^[0-9a-f]{7,39}$", ref)) stop("Give the full 40-character SHA for ", url, " (got ", ref, ")")
    stop("Ref ", ref, " not found in ", url)
  }
  # Prefer a peeled tag (^{}) so annotated tags resolve to the commit.
  peeled <- grep("\\^\\{\\}$", lines, value = TRUE)
  sub("\\s.*$", "", if (length(peeled)) peeled[1] else lines[1])
}

run_git <- function(args) {
  out <- suppressWarnings(system2("git", args, stdout = TRUE, stderr = TRUE))
  status <- attr(out, "status") %||% 0L
  if (status != 0) stop("git ", paste(args, collapse = " "), " failed:\n", paste(out, collapse = "\n"))
  paste(out, collapse = "\n")
}

# package_dir and function sources need the package installed in the project library.
.installed_this_run <- new.env()
.installed_this_run$refs <- character()

ensure_source_package <- function(pkg_spec) {
  if (is.null(pkg_spec)) return(NULL)
  ref <- if (!is.null(pkg_spec$cran)) pkg_spec$cran
    else if (!is.null(pkg_spec$github)) paste0(pkg_spec$github, if (!is.null(pkg_spec$ref)) paste0("@", pkg_spec$ref) else "")
    else if (!is.null(pkg_spec$local)) paste0("local::", resolve_path(pkg_spec$local))
    else stop("package needs one of cran, github or local")
  name <- pkg_spec$name %||% pkg_spec$cran %||%
    if (!is.null(pkg_spec$github)) sub("^.*/", "", pkg_spec$github)
    else read.dcf(file.path(resolve_path(pkg_spec$local), "DESCRIPTION"), "Package")[[1]]
  # Local packages are reinstalled once per build run so edits are picked up.
  fresh_local <- !is.null(pkg_spec$local) && !ref %in% .installed_this_run$refs
  if (fresh_local || !nzchar(system.file(package = name, lib.loc = project_lib()))) {
    log_step("Installing ", ref, " into the project library")
    pak::pkg_install(ref, lib = project_lib(), ask = FALSE, upgrade = FALSE)
    .installed_this_run$refs <- c(.installed_this_run$refs, ref)
  }
  list(name = name, ref = ref, kind = names(pkg_spec)[names(pkg_spec) %in% c("cran", "github", "local")][1])
}

stage_package_dir <- function(src, dest, files = NULL) {
  pkg <- ensure_source_package(src$package)
  path <- system.file(src$path, package = pkg$name, lib.loc = project_lib())
  if (!nzchar(path)) stop("Folder ", src$path, " not found in installed package ", pkg$name)
  # No hint for the package itself: runApp() sources the folder in a fresh
  # environment, so any use of the package is an explicit pkg:: or library()
  # call that renv::dependencies() already finds.
  copied <- copy_app_dir(path, dest, files)
  list(type = "package_dir", package = pkg, path = src$path, copied = copied)
}

stage_function <- function(src, dest, id, files = NULL, builtin = webr_builtin_packages()) {
  pkg <- ensure_source_package(src$package)
  call <- src$call %||% stop("function source needs call: pkg::fn()")
  cls <- classify_fn(call, pkg$name)
  # An app object made by shinyAppDir(): stage its folder when calling the function
  # in the browser would not find it there.
  if (cls$kind %in% c("returns_app", "captured_object") && !is.null(cls$app_dir)) {
    why <- app_dir_unavailable(cls$app_dir, pkg$name, builtin)
    if (!is.null(why)) {
      cls$detail <- sprintf("%s made by shinyAppDir(); its folder is staged, because %s", cls$detail, why)
      cls$kind <- "app_dir"
    }
  }
  log_step(id, ": ", call, " -> ", cls$kind)
  unlink(dest, recursive = TRUE)
  dir.create(dest, recursive = TRUE)
  if (cls$kind == "returns_app") {
    writeLines(c(
      sprintf("# Generated by shiny-gallery from %s, which returns a Shiny app object.", call),
      sprintf("library(%s)", pkg$name),
      call
    ), file.path(dest, "app.R"))
  } else if (cls$kind == "app_dir") {
    copy_app_dir(cls$app_dir, dest, files)
  } else if (cls$kind == "captured_object") {
    writeLines(capture_shim_app(call, pkg$name), file.path(dest, "app.R"))
  } else {
    stop(id, ": could not work out how ", call, " starts its app: ", cls$detail)
  }
  list(type = "function", call = call, package = pkg, classified_as = cls$kind, detail = cls$detail)
}

# NULL if the folder of a shinyAppDir() app will exist in the browser, otherwise
# why not. It exists there only when it ships with the package the function comes
# from, and that package is installed from a full binary: webR's own built-in copies
# of shiny, bslib and the like leave out extra folders (shiny's examples/, for one).
app_dir_unavailable <- function(app_dir, pkg, builtin = webr_builtin_packages()) {
  home <- system.file(package = pkg, lib.loc = project_lib())
  inside <- nzchar(home) && startsWith(normalizePath(app_dir), paste0(normalizePath(home), "/"))
  if (!inside) return(sprintf("it is not part of the %s package, so it would not exist in the browser", pkg))
  if (pkg %in% builtin) return(sprintf("webR's built-in copy of %s leaves out extra folders such as this one", pkg))
  NULL
}

# app.R for functions that call shiny::runApp()/runGadget() themselves: swap those
# for capturing versions while the package's function runs, then restore them.
capture_shim_app <- function(call, pkg) {
  c(
    sprintf("# Generated by shiny-gallery. %s starts its own server with shiny::runApp()", call),
    "# or runGadget(), so the app object is captured instead of letting it start one.",
    "library(shiny)",
    ".gallery_app <- NULL",
    ".gallery_swap <- function(env, name, value) {",
    "  if (!exists(name, envir = env, inherits = FALSE)) return(NULL)",
    "  old <- get(name, envir = env, inherits = FALSE)",
    "  locked <- bindingIsLocked(name, env)",
    "  if (locked) unlockBinding(name, env)",
    "  assign(name, value, envir = env)",
    "  if (locked) lockBinding(name, env)",
    "  old",
    "}",
    ".gallery_capture <- function(appDir = getwd(), ...) {",
    "  .gallery_app <<- appDir",
    "  invisible(NULL)",
    "}",
    ".gallery_capture_gadget <- function(app, server = NULL, ...) {",
    "  .gallery_app <<- if (is.null(server)) app else shiny::shinyApp(app, server)",
    "  invisible(NULL)",
    "}",
    sprintf("suppressPackageStartupMessages(library(%s))", pkg),
    sprintf(".gallery_envs <- list(asNamespace('shiny'), parent.env(asNamespace('%s')))", pkg),
    ".gallery_old <- lapply(.gallery_envs, function(env) list(",
    "  runApp = .gallery_swap(env, 'runApp', .gallery_capture),",
    "  runGadget = .gallery_swap(env, 'runGadget', .gallery_capture_gadget)",
    "))",
    "tryCatch(",
    sprintf("  %s,", call),
    "  finally = for (i in seq_along(.gallery_envs)) for (nm in names(.gallery_old[[i]])) {",
    "    if (!is.null(.gallery_old[[i]][[nm]])) .gallery_swap(.gallery_envs[[i]], nm, .gallery_old[[i]][[nm]])",
    "  }",
    ")",
    "if (inherits(.gallery_app, 'shiny.appobj')) .gallery_app else shiny::shinyAppDir(.gallery_app)"
  )
}

# A hidden block that only exists so renv::dependencies() (used by shinylive at
# export time and in the browser) sees packages the code loads indirectly. It goes
# at the top: at the end it would replace the app object as app.R's last value,
# and shinyAppDir() would refuse the file.
HINT_MARKER <- "# shiny-gallery: packages loaded indirectly"

add_hint_block <- function(dir, pkgs, why = "listed under hints in gallery.yml") {
  if (!length(pkgs)) return(invisible())
  target <- if (file.exists(file.path(dir, "app.R"))) file.path(dir, "app.R") else file.path(dir, "server.R")
  lines <- remove_hint_block(readLines(target, warn = FALSE))
  block <- c(HINT_MARKER, sprintf("# (%s), so shinylive bundles them.", why),
             "if (FALSE) {", sprintf("  library(%s)", unique(pkgs)), "}", "")
  writeLines(c(block, lines), target)
}

# Removes an earlier block, wherever it is (older builds put it at the end).
remove_hint_block <- function(lines) {
  start <- which(lines == HINT_MARKER)[1]
  if (is.na(start)) return(lines)
  close <- which(seq_along(lines) > start & lines == "}")[1]
  end <- if (is.na(close)) length(lines) else close
  if (end < length(lines) && !nzchar(lines[end + 1])) end <- end + 1
  out <- lines[-(start:end)]
  while (length(out) && !nzchar(out[length(out)])) out <- out[-length(out)]
  out
}

# `install: [local::../mypkg]` is relative to the app's folder (the base), not to
# wherever R was started.
resolve_install_refs <- function(refs) {
  if (!length(refs)) return(character())
  vapply(refs, function(r) {
    if (!startsWith(r, "local::")) return(r)
    p <- sub("^local::", "", r)
    if (grepl("^(/|~)", p)) return(r)
    paste0("local::", normalizePath(file.path(ss_base(), p), mustWork = FALSE))
  }, character(1), USE.NAMES = FALSE)
}
