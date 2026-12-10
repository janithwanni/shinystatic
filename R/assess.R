# Static assessment of a staged app (tiers 1 and 2 of the plan):
#   1. every package the app needs, and every package those need, has a WASM binary
#   2. no known hazards: packages that exist but fail, and risky code patterns
# Also checks file sizes against shinylive's and Cloudflare's limits.

read_hazards <- function(file = ss_resource("hazards.yml")) yaml::read_yaml(file)

app_packages <- function(stage) {
  deps <- renv::dependencies(stage, quiet = TRUE, progress = FALSE)
  unique(deps$Package[!is.na(deps$Package) & nzchar(deps$Package)])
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
          id = p$id, severity = p$severity, reason = p$reason, autofix = p$autofix,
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
    direct <- p %in% top
    pkg_hazards[[length(pkg_hazards) + 1]] <- list(
      id = paste0("package:", p), package = p, severity = if (direct) h$severity else "info",
      reason = h$reason,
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
  add <- function(severity, id, reason, detail = NULL) {
    problems[[length(problems) + 1]] <<- list(severity = severity, id = id, reason = reason, detail = detail)
  }
  for (m in missing) {
    via <- if (length(m$chain) > 1) paste("needed via", paste(m$chain, collapse = " > ")) else "used directly by the app"
    why <- not_local[[m$package]]
    add("block", paste0("missing:", m$package),
        sprintf("No WebAssembly build of %s", m$package),
        if (!is.null(why) && why != "not installed in the project library") paste0(via, "; can't ship it as a local build because ", why) else via)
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
          "It loads, but any of its code that calls functions added after webR's R version fails in the browser")
    }
  }
  for (r in runs) {
    if (!isTRUE(r$shim_ok)) {
      add("block", paste0("runtime:no-shim:", r$name),
          sprintf("`runtimes: %s:` needs shims/%s/DESCRIPTION, which does not exist", r$name, r$name))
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
            sprintf("Not available as Pyodide %s packages: %s", lock$info$version, paste(unknown, collapse = ", ")),
            "Pure-Python packages can be vendored next to the app and imported from there; compiled ones need a Pyodide build")
        next
      }
    }
    add("info", paste0("runtime:", r$name),
        sprintf("%s is provided by the %s shim over the %s runtime (%s), not by a WebAssembly build",
                r$package, r$name, r$backend, local[[r$package]]$version %||% "dev"))
  }
  for (h in pkg_hazards) add(h$severity, h$id, paste0(h$package, ": ", h$reason), h$via)
  for (h in pattern_hits) add(h$severity, paste0("code:", h$id), h$reason, paste0(h$where, ": ", h$snippet))
  for (id in names(fixed)) add("info", paste0("autofix:", id), paste("Fixed automatically:", fixed[[id]]))
  for (d in drift) {
    add("warn", paste0("version:", d$package),
        sprintf("%s is %s locally but %s as WebAssembly; check the app works with the older version", d$package, d$local, d$wasm))
  }
  for (b in big) add("block", "file:too-big", "File over shinylive's 100 MB limit", basename(b))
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
            sprintf("%s (%.0f MiB) is the JVM's class path, so it cannot be split or lazily downloaded; shrink it or host it elsewhere",
                    served_all[i], served_sizes[i] / 1024^2))
        next
      }
      # Read through webR's file system, so it ships as .partN pieces behind one
      # lazy file (served_split_plan()); the visitor downloads all of it on first read.
      add("info", "file:served-split", sprintf("Served file over the %d MiB per-file limit is served in parts and read as one file", cfg$limits$max_file_mib),
          sprintf("%s (%.0f MiB)", served_all[i], served_sizes[i] / 1024^2))
    }
  } else if (length(unlist(app$files$serve))) {
    add("warn", "file:served-none", "files: serve: matched no files", paste(unlist(app$files$serve), collapse = ", "))
  }
  if (app_json > limit) {
    add("block", "file:app-json", sprintf("App files would make app.json about %.0f MiB, over the %d MiB per-file limit",
                                         app_json / 1024^2, cfg$limits$max_file_mib),
        "List the large data files under files: serve: in _shinystatic.yml, so they are served separately")
  } else if (app_json > 5 * 1024^2) {
    add("warn", "file:app-json", sprintf("App files add about %.1f MiB to the first load (app.json)", app_json / 1024^2))
  }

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
    local_builds = as.list(names(local))
  )
}
