# Porting hooks from gallery.yml (port:), applied to the staged copy only.
# The original app is never modified.
#
#   prebuild  an R script run natively at build time, e.g. to snapshot a database
#             or an API into a file the browser version can read. It gets the
#             staged folder in the STAGE_DIR environment variable.
#   overlay   a folder whose files are copied over the staged app (replacements
#             for code that cannot run in the browser).
#   hints     packages the app loads indirectly (Suggests, requireNamespace in a
#             dependency) that shinylive would otherwise not bundle.

apply_porting <- function(app, dest) {
  port <- app$port
  if (is.null(port)) return(invisible(FALSE))
  if (!is.null(port$prebuild)) run_prebuild(resolve_path(port$prebuild), dest, app$id)
  if (!is.null(port$overlay)) {
    overlay <- resolve_path(port$overlay)
    if (!dir.exists(overlay)) stop(app$id, ": overlay folder not found: ", overlay)
    files <- list.files(overlay, recursive = TRUE, all.files = TRUE)
    for (f in files) {
      target <- file.path(dest, f)
      dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
      file.copy(file.path(overlay, f), target, overwrite = TRUE)
    }
    log_step(app$id, ": overlay copied ", length(files), " file(s)")
  }
  if (length(port$hints)) add_hint_block(dest, unlist(port$hints))
  invisible(TRUE)
}

run_prebuild <- function(script, dest, id) {
  if (!file.exists(script)) stop(id, ": prebuild script not found: ", script)
  log_step(id, ": running prebuild ", basename(script))
  # The prebuild sees the project library first and then the user's normal R
  # library, because it may need native-only packages such as a database driver.
  # Set for the child with with_envvar(), not system2(env =): that puts
  # NAME=value before the command, which only Unix shells understand.
  out <- withr::with_envvar(
    c(STAGE_DIR = dest, GALLERY_ROOT = ss_base(), SHINYSTATIC_BASE = ss_base(), R_LIBS = project_lib()),
    suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), shQuote(script), stdout = TRUE, stderr = TRUE))
  )
  if (!is.null(attr(out, "status")) && attr(out, "status") != 0) {
    stop(id, ": prebuild failed:\n", paste(tail(out, 20), collapse = "\n"))
  }
  invisible(out)
}
