# Automatic fixes: small, well-understood changes the build makes to the staged
# copy (never the original app) so that common code runs in the browser without a
# hand-written port. Each fix is reported as a note, and hazard patterns that list
# it under `autofix:` in hazards.yml are downgraded from block/warn to a note when
# it was applied.
#
#   google-fonts   font_google("X") -> font_google("X", local = FALSE). bslib would
#                  otherwise download the font with curl, which has no network in
#                  webR, and the app stops before its UI renders.
#   parallel-fork  parallel::mclapply(), mcmapply() and pvec() run sequentially.
#                  In webR they always fail ("unable to fork"), even without
#                  mc.cores, because detectCores() is NA.
#   future-plan    future::plan() with a multi-process strategy (multisession with
#                  workers, cluster, callr, ...) uses sequential instead. Those
#                  plans otherwise error in webR (no Rscript, no processes).
#
# Verified 2026-12-05 in webR 0.6.0 under Node (scratch test of the prelude below).

AUTOFIX_MARKER <- "# ---- shiny-gallery: browser shims"

apply_autofixes <- function(stage, hazards = read_hazards()) {
  applied <- list()
  n <- fix_google_fonts(stage)
  if (n > 0) applied[["google-fonts"]] <- sprintf("%d font_google() call(s) changed to local = FALSE, so the browser loads the font", n)

  code <- staged_r_code(stage)
  uses <- function(id) {
    p <- Filter(function(p) identical(p$id, id), hazards$patterns)
    length(p) && any(grepl(p[[1]]$regex, code, perl = TRUE))
  }
  shims <- character()
  if (uses("fork")) {
    shims <- c(shims, "parallel-fork")
    applied[["parallel-fork"]] <- "parallel::mclapply(), mcmapply() and pvec() run sequentially in the browser"
  }
  if (uses("future-plan")) {
    shims <- c(shims, "future-plan")
    applied[["future-plan"]] <- "future::plan() with a multi-process strategy runs sequentially in the browser"
  }
  if (length(shims)) add_shim_prelude(stage, shims)
  applied
}

# All R code of the stage with comments removed, one string per line.
staged_r_code <- function(stage) {
  files <- list.files(stage, pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
  strip_r_comments(unlist(lapply(files, readLines, warn = FALSE)))
}

# A font_google( ... ) call with at most one level of nested parentheses.
FONT_CALL <- "font_google\\s*\\(((?:[^()]|\\([^()]*\\))*)\\)"

fix_google_fonts <- function(stage) {
  files <- list.files(stage, pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
  changed <- 0L
  for (f in files) {
    x <- readLines(f, warn = FALSE)
    hit <- grepl(FONT_CALL, x, perl = TRUE)
    if (!any(hit)) next
    new <- x
    for (i in which(hit)) {
      m <- gregexpr(FONT_CALL, x[i], perl = TRUE)
      calls <- regmatches(x[i], m)[[1]]
      fixed <- vapply(calls, function(cl) {
        if (grepl("\\blocal\\s*=", cl, perl = TRUE)) return(cl)
        args <- trimws(sub(FONT_CALL, "\\1", cl, perl = TRUE))
        paste0("font_google(", args, if (nzchar(args)) ", " else "", "local = FALSE)")
      }, character(1), USE.NAMES = FALSE)
      regmatches(new[i], m) <- list(fixed)
    }
    if (!identical(new, x)) {
      changed <- changed + sum(new != x)
      writeLines(new, f)
    }
  }
  changed
}

# Prepended to app.R, or to global.R for ui.R/server.R apps (created if needed),
# so it runs before any of the app's own code. Natively it does nothing.
add_shim_prelude <- function(stage, shims) {
  target <- if (file.exists(file.path(stage, "app.R"))) file.path(stage, "app.R") else file.path(stage, "global.R")
  old <- if (file.exists(target)) readLines(target, warn = FALSE) else character()
  if (any(startsWith(old, AUTOFIX_MARKER))) return(invisible(FALSE))
  writeLines(c(shim_prelude(shims), old), target)
  invisible(TRUE)
}

# The function names are only ever written as strings here: the hazard patterns
# and renv::dependencies() scan this code too.
shim_prelude <- function(shims) {
  body <- c(
    "  patch <- function(pkg, fns) {",
    "    apply <- function(env) for (nm in names(fns)) {",
    "      if (!exists(nm, envir = env, inherits = FALSE)) next",
    "      locked <- bindingIsLocked(nm, env)",
    "      if (locked) unlockBinding(nm, env)",
    "      assign(nm, fns[[nm]], envir = env)",
    "      if (locked) lockBinding(nm, env)",
    "    }",
    "    if (isNamespaceLoaded(pkg)) apply(asNamespace(pkg))",
    "    if (paste0(\"package:\", pkg) %in% search()) apply(as.environment(paste0(\"package:\", pkg)))",
    "    setHook(packageEvent(pkg, \"onLoad\"), function(...) apply(asNamespace(pkg)))",
    "    setHook(packageEvent(pkg, \"attach\"), function(...) apply(as.environment(paste0(\"package:\", pkg))))",
    "  }"
  )
  if ("parallel-fork" %in% shims) body <- c(body,
    "  # parallel: no fork() in WebAssembly, so run the work in this process.",
    "  patch(\"parallel\", list(",
    "    mclapply = function(X, FUN, ..., mc.preschedule = TRUE, mc.set.seed = TRUE, mc.silent = FALSE,",
    "                        mc.cores = 1L, mc.cleanup = TRUE, mc.allow.recursive = TRUE, affinity.list = NULL)",
    "      lapply(X, FUN, ...),",
    "    mcmapply = function(FUN, ..., MoreArgs = NULL, SIMPLIFY = TRUE, USE.NAMES = TRUE, mc.preschedule = TRUE,",
    "                        mc.set.seed = TRUE, mc.silent = FALSE, mc.cores = 1L, mc.cleanup = TRUE, affinity.list = NULL)",
    "      mapply(FUN, ..., MoreArgs = MoreArgs, SIMPLIFY = SIMPLIFY, USE.NAMES = USE.NAMES),",
    "    pvec = function(v, FUN, ..., mc.set.seed = TRUE, mc.silent = FALSE, mc.cores = 1L, mc.cleanup = TRUE)",
    "      FUN(v, ...)",
    "  ))",
    "  options(mc.cores = 1L)"
  )
  if ("future-plan" %in% shims) body <- c(body,
    "  # future: no extra R processes in WebAssembly, so multi-process plans run sequentially.",
    "  multi <- c(\"multiprocess\", \"multisession\", \"multicore\", \"cluster\", \"callr\", \"mirai_multisession\", \"mirai_cluster\")",
    "  # force(): orig must be read now, before plan's binding is replaced by the wrapper.",
    "  wrap_plan <- function(orig) { force(orig); function(strategy = NULL, ...) {",
    "    s <- substitute(strategy)",
    "    val <- tryCatch(eval(s, parent.frame()), error = function(e) NULL)",
    "    if ((is.function(val) && inherits(val, multi)) || (is.character(val) && length(val) == 1 && val %in% multi)) {",
    "      message(\"shiny-gallery: running future's plan sequentially (no extra R processes in the browser)\")",
    "      return(invisible(orig(get(\"sequential\", envir = asNamespace(\"future\")), substitute = FALSE)))",
    "    }",
    "    cl <- match.call()",
    "    cl[[1]] <- orig",
    "    eval(cl, parent.frame())",
    "  }}",
    "  if (isNamespaceLoaded(\"future\")) {",
    "    patch(\"future\", list(plan = wrap_plan(get(\"plan\", envir = asNamespace(\"future\")))))",
    "  } else {",
    "    setHook(packageEvent(\"future\", \"onLoad\"), function(...)",
    "      patch(\"future\", list(plan = wrap_plan(get(\"plan\", envir = asNamespace(\"future\"))))))",
    "  }"
  )
  c(
    paste0(AUTOFIX_MARKER, " ", strrep("-", max(0, 78 - nchar(AUTOFIX_MARKER) - 1))),
    "# Added by the gallery build: makes code that needs extra processes run in this",
    "# one when the app runs in the browser (webR). Natively it does nothing.",
    "if (identical(R.version$os, \"emscripten\")) local({",
    body,
    "})",
    paste0("# ", strrep("-", 77)),
    ""
  )
}
