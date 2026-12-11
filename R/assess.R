# Static assessment of a staged app (tiers 1 and 2 of the plan):
#   1. every package the app needs, and every package those need, has a WASM binary
#   2. no known hazards: packages that exist but fail, and risky code patterns
# Also checks file sizes against shinylive's and Cloudflare's limits.

read_hazards <- function(file = ss_resource("hazards.yml")) yaml::read_yaml(file)

app_packages <- function(stage) {
  deps <- renv::dependencies(stage, quiet = TRUE, progress = FALSE)
  deps <- deps[!is.na(deps$Package) & nzchar(deps$Package), , drop = FALSE]
  pkgs <- unique(deps$Package)
  # renv reads a DESCRIPTION's Depends and Imports as dependencies. An app kept
  # as a package project often lists packages there that its code never loads
  # (arrow for a data-raw script, pkgload, testthat). Those are kept apart, so
  # one with no WebAssembly build doesn't block an app that doesn't need it.
  # An app that loads itself with load_all() does need them all.
  from_desc <- basename(deps$Source) == "DESCRIPTION"
  desc_only <- setdiff(deps$Package[from_desc], deps$Package[!from_desc])
  if (length(desc_only) && uses_load_all(stage)) desc_only <- character()
  attr(pkgs, "description_only") <- desc_only
  pkgs
}

uses_load_all <- function(stage) {
  files <- list.files(stage, pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
  any(vapply(files, function(f) any(grepl("load_all\\s*\\(", strip_r_comments(readLines(f, warn = FALSE)))), logical(1)))
}

strip_r_comments <- function(lines) {
  # Good enough for scanning: drops text after a # that is not inside a string.
  vapply(lines, function(l) {
    chars <- strsplit(l, "")[[1]]
    quote <- ""
    for (i in seq_along(chars)) {
      ch <- chars[i]
      if (nzchar(quote)) {
        if (ch == quote && (i == 1 || chars[i - 1] != "\\")) quote <- ""
      } else if (ch %in% c("\"", "'", "`")) {
        quote <- ch
      } else if (ch == "#") {
        return(substr(l, 1, i - 1))
      }
    }
    l
  }, character(1), USE.NAMES = FALSE)
}

scan_patterns <- function(stage, patterns) {
  # Relative names from list.files(): building a regex from `stage` breaks on
  # Windows paths (backslashes, short names such as RUNNER~1).
  rels <- list.files(stage, pattern = "\\.[Rr]$", recursive = TRUE)
  hits <- list()
  for (rel in rels) {
    lines <- strip_r_comments(readLines(file.path(stage, rel), warn = FALSE))
    for (p in patterns) {
      at <- grep(p$regex, lines, perl = TRUE)
      if (length(at)) {
        hits[[length(hits) + 1]] <- list(
          id = p$id, severity = p$severity, reason = p$reason, autofix = p$autofix, fix = p$fix,
          where = sprintf("%s:%s", rel, paste(head(at, 5), collapse = ",")),
          snippet = trimws(substr(lines[at[1]], 1, 120))
        )
      }
    }
  }
  hits
}

# shinylive puts every app file into app.json, which the browser loads up front.
# Binary files are base64-encoded (about 4/3 larger).
estimate_app_json_bytes <- function(stage, exclude = character()) {
  files <- setdiff(list.files(stage, recursive = TRUE, all.files = TRUE), exclude)
  files <- file.path(stage, files)
  sizes <- file.size(files)
  text <- grepl("\\.(R|r|Rmd|md|csv|tsv|txt|json|js|css|html|yml|yaml|svg)$", files)
  sum(sizes[text]) + ceiling(sum(sizes[!text]) * 4 / 3)
}

assess_app <- function(app, staged, cfg = read_config(), db = wasm_index(cfg),
                       builtin = webr_builtin_packages(cfg), hazards = read_hazards()) {
  stage <- staged$stage
  top <- app_packages(stage)
  desc_only <- attr(top, "description_only")
  # Missing pure-R packages installed in the project library are shipped as local
  # builds; resolve again until no more can be added (their deps may be missing too).
  # A shim (runtimes/) is available from the start: it is shipped like a local build.
  runs <- staged$runtimes %||% list()
  local <- list()
  for (r in runs) if (isTRUE(r$shim_ok)) local[[r$package]] <- shim_info(r$name)
  not_local <- list()
  repeat {
    closure <- resolve_closure(top, db, builtin, local)
    candidates <- setdiff(names(Filter(function(x) x$source == "missing", closure)), c(names(local), names(not_local)))
    if (!length(candidates)) break
    for (p in candidates) {
      # Not built (a Docker build of arrow takes long) for a package the app's
      # code doesn't load: only its DESCRIPTION brings it in.
      if (closure[[p]]$chain[1] %in% desc_only) {
        not_local[[p]] <- "only the app's DESCRIPTION lists it"
        next
      }
      info <- local_build_info(p, cfg)
      if (isTRUE(info$ok)) local[[p]] <- info else not_local[[p]] <- info$why
    }
  }
  missing <- Filter(function(x) x$source == "missing", closure)
  # A package a declared shim is meant to provide gets its own, more specific problem
  # below (“runtimes: rJava: needs shims/rJava…”), so it is not reported twice.
  declared <- vapply(runs, function(r) r$package, character(1))
  missing <- Filter(function(m) !(m$package %in% declared), missing)

  # Version drift: the WASM repo can lag CRAN (e.g. S7 1.0.0 locally vs 0.2.2 as WASM).
  # A different major version is worth a warning; the app was written against the local one.
  drift <- list()
  for (x in closure) {
    if (x$source != "wasm-repo") next
    local_v <- tryCatch(as.character(utils::packageVersion(x$package, lib.loc = project_lib())), error = function(e) NA)
    if (is.na(local_v)) next
    lm <- strsplit(local_v, "[.-]")[[1]][1]
    wm <- strsplit(x$wasm_version, "[.-]")[[1]][1]
    if (!identical(lm, wm) && x$package %in% top) {
      drift[[length(drift) + 1]] <- list(package = x$package, local = local_v, wasm = x$wasm_version)
    }
  }

  pkg_hazards <- list()
  for (p in names(closure)) {
    h <- hazards$packages[[p]]
    if (is.null(h)) next
    # The hazard is the real package's (reticulate needs a Python, V8 a
    # cross-origin-isolated page); a declared shim replaces that package.
    if (p %in% declared && isTRUE(local[[p]]$shim)) next
    # A hazard only counts for packages the app uses directly. When it is pulled in
    # by another package (plotly > httr > curl) it is usually never called, so it
    # is recorded as a note that does not change the status.
    direct <- p %in% top && !(p %in% desc_only)
    pkg_hazards[[length(pkg_hazards) + 1]] <- list(
      id = paste0("package:", p), package = p, severity = if (direct) h$severity else "info",
      reason = h$reason, fix = h$fix,
      via = if (direct) "used directly by the app" else paste("via", paste(closure[[p]]$chain, collapse = " > "))
    )
  }
  pattern_hits <- scan_patterns(stage, hazards$patterns)
  # Patterns an automatic fix took care of (see autofix.R) are reported once, as a note.
  fixed <- staged$autofix %||% list()
  pattern_hits <- Filter(function(h) is.null(h$autofix) || is.null(fixed[[h$autofix]]), pattern_hits)

  served <- served_files(stage, app$files$serve)
  mounts <- staged$mounts
  mounted <- if (is.null(mounts)) character() else mounts$to
  served_all <- unique(c(served, mounted))
  files <- list.files(stage, recursive = TRUE, full.names = TRUE, all.files = TRUE)
  sizes <- file.size(files)
  limit <- cfg$limits$max_file_mib * 1024^2
  served_sizes <- c(file.size(file.path(stage, served)), if (is.null(mounts)) numeric() else mounts$size)
  big <- setdiff(files[sizes > 100 * 1024^2], file.path(stage, served))
  app_json <- estimate_app_json_bytes(stage, exclude = served)

  problems <- list()
  add <- function(severity, id, reason, detail = NULL, fix = NULL) {
    problems[[length(problems) + 1]] <<- list(severity = severity, id = id, reason = reason, detail = detail, fix = fix)
  }
  unlisted <- character()
  for (m in missing) {
    via <- if (length(m$chain) > 1) paste("needed via", paste(m$chain, collapse = " > ")) else "used directly by the app"
    why <- not_local[[m$package]]
    detail <- if (!is.null(why) && why != "not installed in the project library") paste0(via, "; can't ship it as a local build because ", why) else via
    # A known way round it (hazards.yml, missing_hints:).
    if (m$chain[1] %in% desc_only) {
      # Only the app's DESCRIPTION asks for it, and the code runs without it.
      # shinylive's export (and, in the browser, its start-up) reads DESCRIPTION
      # and would fail on it, so the build removes the entry that brings it in
      # from the shipped DESCRIPTION (strip_description_packages()).
      unlisted <- c(unlisted, m$chain[1])
      add("info", paste0("description-only:", m$package),
          sprintf("No WebAssembly build of %s, which only the app's DESCRIPTION asks for: %s is left out of the shipped DESCRIPTION",
                  m$package, m$chain[1]),
          paste0(if (length(m$chain) > 1) paste0("needed via ", paste(m$chain, collapse = " > "), "; ") else "",
                 "no code of the app loads it"))
      next
    }
    hint <- hazards$missing_hints[[m$package]]
    if (!is.null(why) && why == "not installed in the project library") {
      add("block", paste0("missing:", m$package), sprintf("%s is not installed, and has no WebAssembly build", m$package), via,
          c(hint, sprintf("If installing %s failed above, the message there says why. Check the name is spelled right.", m$package),
            sprintf("If %s is on GitHub or in a folder of yours, list it in the app's _shinystatic.yml: `install: [owner/%s]` or `install: [local::../%s]`.",
                    m$package, m$package, m$package)))
      next
    }
    add("block", paste0("missing:", m$package), sprintf("No WebAssembly build of %s", m$package), detail,
        c(hint, missing_fix(m, why)))
  }
  for (p in names(local)) {
    if (isTRUE(local[[p]]$shim)) next  # reported below, with its backend
    add("info", paste0("local-build:", p), if (identical(local[[p]]$source, "r-universe"))
      sprintf("%s has compiled code and no build on repo.r-wasm.org, so R-universe's WebAssembly build (%s, from %s) is shipped", p, local[[p]]$version, sub("^https://", "", local[[p]]$repo))
    else if (identical(local[[p]]$kind, "wasm-build"))
      sprintf("%s has compiled code and no WebAssembly build on the repos, so it was built from its source with rwasm (%s)%s", p, local[[p]]$version,
              if (!is.null(local[[p]]$universe_why)) paste0(". Not from R-universe: ", local[[p]]$universe_why) else "")
    else sprintf("%s has no WebAssembly build, so the pure-R package installed locally (%s) is shipped instead%s", p, local[[p]]$version,
                 if (!is.null(local[[p]]$note)) paste0(" (", local[[p]]$note, ")") else ""))
    if (isTRUE(local[[p]]$newer)) {
      add("warn", paste0("local-build:newer-r:", p),
          sprintf("%s was installed under R %s, newer than webR's R %s", p, local[[p]]$built_r, cfg$r_minor),
          "It loads, but any of its code that calls functions added after webR's R version fails in the browser",
          sprintf("Try the app in the browser (serve()); if part of it fails, build the site with R %s instead.", cfg$r_minor))
    }
  }
  for (r in runs) {
    if (!isTRUE(r$shim_ok)) {
      add("block", paste0("runtime:no-shim:", r$name),
          sprintf("`runtimes: %s:` in _shinystatic.yml names no runtime shinystatic has", r$name),
          fix = sprintf("The runtimes are %s (names are case-sensitive). Most apps need no `runtimes:`: they are found from the code.",
                        paste(names(SHIM_BACKENDS), collapse = ", ")))
      next
    }
    if (!isTRUE(r$backend_ok)) {
      add("block", paste0("runtime:no-backend:", r$name),
          sprintf("`runtimes: %s:` asks for the %s backend, but runtimes/%s/index.js does not exist",
                  r$name, r$backend, r$backend))
      next
    }
    if (identical(r$backend, "pyodide") && is.null(r$options$indexURL) && length(r$options$packages)) {
      lock <- tryCatch(jsonlite::read_json(file.path(pyodide_dist_dir(cfg), "pyodide-lock.json")), error = function(e) NULL)
      unknown <- if (is.null(lock)) character() else pyodide_closure(r$options$packages, lock)$unknown
      if (length(unknown)) {
        add("block", paste0("runtime:pyodide-package:", r$name),
            sprintf("Not available as Pyodide %s packages: %s", pyodide_version(pyodide_dist_dir(cfg), lock), paste(unknown, collapse = ", ")),
            fix = c("Check the names against https://pyodide.org/en/stable/usage/packages-in-pyodide.html (the import name can differ from the pip name).",
                    "A pure-Python package can be copied into the app's folder and imported from there; one with compiled code needs a Pyodide build."))
        next
      }
    }
    add("info", paste0("runtime:", r$name),
        sprintf("%s is provided by the %s shim over the %s runtime (%s), not by a WebAssembly build",
                r$package, r$name, r$backend, local[[r$package]]$version %||% "dev"))
  }
  for (h in pkg_hazards) add(h$severity, h$id, paste0(h$package, ": ", h$reason), h$via, h$fix)
  for (h in pattern_hits) add(h$severity, paste0("code:", h$id), h$reason, paste0(h$where, ": ", h$snippet), h$fix)
  for (id in names(fixed)) add("info", paste0("autofix:", id), paste("Fixed automatically:", fixed[[id]]))
  for (d in drift) {
    add("warn", paste0("version:", d$package),
        sprintf("%s is %s locally but %s as WebAssembly", d$package, d$local, d$wasm),
        fix = sprintf("Try the app in the browser (serve()): it will run with %s %s. If it relies on something newer, the app's code needs to work with that version.", d$package, d$wasm))
  }
  for (b in big) add("block", "file:too-big", "File over shinylive's 100 MB limit", substring(b, nchar(stage) + 2),
                     sprintf("Serve it next to the app instead: in _shinystatic.yml, `files: {serve: [\"%s\"]}`. If the app doesn't need it, `files: {exclude: [\"%s\"]}`.",
                             substring(b, nchar(stage) + 2), substring(b, nchar(stage) + 2)))
  # A runtime jar over the limit: a backend that takes a class path (CheerpJ)
  # gets it split into several jars at export (split_runtime_jars()), so that is
  # only a note; for any other backend it is a warning, not a block.
  jars_of <- function(rs) {
    j <- unlist(lapply(rs, function(r) as.character(r$options$jars)))
    if (is.null(j)) character() else basename(j)
  }
  splittable <- Filter(function(r) isTRUE(r$backend %in% SPLIT_JAR_BACKENDS), runs)
  runtime_jar <- basename(served_all) %in% jars_of(runs)
  split_jar_ok <- basename(served_all) %in% jars_of(splittable)
  if (length(served_all)) {
    add("info", "file:served", sprintf("%d data file(s), %.0f MB in all, are served next to the app and downloaded only when it reads them",
                                       length(served_all), sum(served_sizes) / 1e6))
    for (i in which(served_sizes > limit)) {
      if (split_jar_ok[i]) {
        add("info", "file:runtime-jar-split",
            sprintf("Runtime jar over the %d MiB per-file limit is split into smaller jars at export", cfg$limits$max_file_mib),
            sprintf("%s (%.0f MiB)", served_all[i], served_sizes[i] / 1024^2))
        next
      }
      if (runtime_jar[i]) {
        add("warn", "file:runtime-jar-over-limit",
            sprintf("Runtime jar over the %d MiB per-file limit", cfg$limits$max_file_mib),
            sprintf("%s (%.0f MiB) is the JVM's class path, so it cannot be split or lazily downloaded", served_all[i], served_sizes[i] / 1024^2),
            "Shrink the jar (drop classes the app does not use), or raise the limit if the host allows bigger files: options(shinystatic.config = list(limits = list(max_file_mib = 100))).")
        next
      }
      # Read through webR's file system, so it ships as .partN pieces behind one
      # lazy file (served_split_plan()); the visitor downloads all of it on first read.
      add("info", "file:served-split", sprintf("Served file over the %d MiB per-file limit is served in parts and read as one file", cfg$limits$max_file_mib),
          sprintf("%s (%.0f MiB)", served_all[i], served_sizes[i] / 1024^2))
    }
  } else if (length(unlist(app$files$serve))) {
    add("warn", "file:served-none", "files: serve: matched no files", paste(unlist(app$files$serve), collapse = ", "),
        "Paths are relative to the app's folder. `*` matches within one folder and `**` across folders: `data/**` is everything under data/.")
  }
  if (app_json > limit) {
    add("block", "file:app-json", sprintf("App files would make app.json about %.0f MiB, over the %d MiB per-file limit",
                                         app_json / 1024^2, cfg$limits$max_file_mib),
        fix = "List the large data files under `files: serve:` in _shinystatic.yml (for example `files: {serve: [\"data/**\"]}`), so they are served separately and downloaded only when read.")
  } else if (app_json > 5 * 1024^2) {
    add("warn", "file:app-json", sprintf("App files add about %.1f MiB to the first load (app.json)", app_json / 1024^2),
        fix = "Visitors wait for all of it before the app starts. List large data files under `files: serve:` in _shinystatic.yml so they load only when read.")
  }

  # R data the app ships (in app.json, served or mounted) that needs a package
  # to load: ALTREP vectors such as arrow's, or namespace references.
  available <- unique(c(builtin, names(local), names(Filter(function(x) x$source != "missing", closure))))
  data_files <- files[grepl(R_DATA_FILE, files, ignore.case = TRUE)]
  shipped_data <- c(
    stats::setNames(data_files, substring(data_files, nchar(stage) + 2)),
    if (!is.null(mounts)) stats::setNames(mounts$from, mounts$to)
  )
  for (p in data_file_problems(shipped_data, available)) add(p$severity, p$id, p$reason, p$detail)

  severities <- vapply(problems, `[[`, character(1), "severity")
  status <- if (any(severities == "block")) "blocked" else if (any(severities == "warn")) "runs-with-warnings" else "runs"

  list(
    id = app$id,
    status = status,
    ported = !is.null(app$port),
    # as.list(): keep one-element vectors as JSON arrays (auto_unbox would make them strings).
    packages = list(
      top_level = as.list(sort(top)),
      closure = unname(lapply(closure, function(x) x[c("package", "source", "wasm_version", "top_level")])),
      missing = as.list(unname(vapply(missing, `[[`, character(1), "package")))
    ),
    problems = problems,
    app_json_bytes = app_json,
    local_builds = as.list(names(local)),
    # DESCRIPTION entries the build removes from the shipped copy (see above).
    description_unlisted = as.list(unique(unlisted))
  )
}

# Removes packages from the staged app's DESCRIPTION (Depends, Imports,
# LinkingTo), leaving the rest of the file as it is.
strip_description_packages <- function(stage, pkgs) {
  pkgs <- unlist(pkgs)
  f <- file.path(stage, "DESCRIPTION")
  if (!length(pkgs) || !file.exists(f)) return(invisible(character()))
  d <- read.dcf(f, keep.white = c("Depends", "Imports", "LinkingTo"))
  removed <- character()
  for (field in intersect(c("Depends", "Imports", "LinkingTo"), colnames(d))) {
    entries <- trimws(strsplit(d[1, field], ",")[[1]])
    entries <- entries[nzchar(entries)]
    name <- sub("[[:space:]]*\\(.*$", "", entries)
    drop <- name %in% pkgs
    removed <- c(removed, name[drop])
    d[1, field] <- paste0("\n    ", paste(entries[!drop], collapse = ",\n    "))
    if (!any(!drop)) d[1, field] <- NA
  }
  d <- d[, !is.na(d[1, ]), drop = FALSE]
  write.dcf(d, f, keep.white = colnames(d))
  invisible(unique(removed))
}

# What to do about a package with no WebAssembly build that could not be
# shipped another way. `why` is local_build_info()'s reason.
missing_fix <- function(m, why) {
  p <- m$package
  why <- why %||% ""
  dep <- if (length(m$chain) > 1) sprintf(" %s needs it, so the fix may be to drop or replace %s.", m$chain[length(m$chain) - 1], m$chain[1]) else ""
  if (grepl("Docker, which is not running", why, fixed = TRUE)) {
    return(sprintf("Start Docker, then export again: shinystatic builds %s for WebAssembly in it (once; later builds reuse it).", p))
  }
  if (grepl("an export builds it", why, fixed = TRUE)) {
    return(sprintf("export() builds %s for WebAssembly in Docker, so this goes away if Docker is running when you export (%s checks).", p, cmd_hint("doctor")))
  }
  if (grepl("^it was installed for R", why)) {
    return(sprintf("Install %s under R 4.x (the major version webR runs) and build the site with that R.", p))
  }
  paste0(sprintf("%s cannot run in the browser.", p), dep,
         " If the app only needs its result, compute it at build time with a `port: prebuild:` script and save it with saveRDS().")
}
