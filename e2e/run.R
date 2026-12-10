# Exports every app in e2e/apps into one site with the installed shinystatic:
#   Rscript e2e/run.R [site folder, default e2e/site]
# Then check it in Chrome:  node e2e/check.mjs e2e/site
args <- commandArgs(TRUE)
site <- normalizePath(if (length(args)) args[1] else "e2e/site", mustWork = FALSE)

# The H2 database jar is downloaded, not kept in git.
h2 <- "e2e/apps/rjdbc-h2/java/h2.jar"
if (!file.exists(h2)) {
  dir.create(dirname(h2), showWarnings = FALSE)
  utils::download.file("https://repo1.maven.org/maven2/com/h2database/h2/1.4.200/h2-1.4.200.jar", h2, mode = "wb", quiet = TRUE)
}

# Inside a git repository shinystatic ships only what git would commit, so the
# downloaded jar and the shared check.R would be left out. The apps are exported
# from a copy outside the repository, with the same layout (local-package
# installs ../../pkgs/xpkg).
work <- tempfile("e2e-")
dir.create(work)
file.copy(c("e2e/apps", "e2e/pkgs"), work, recursive = TRUE)
apps <- list.dirs(file.path(work, "apps"), recursive = FALSE)
for (a in apps) file.copy("e2e/check.R", file.path(a, "check.R"), overwrite = TRUE)
# served-files reads a 3 MiB file by range; it is written here, not kept in git.
writeBin(as.raw(seq(0, 3 * 1024^2 - 1) %% 251), file.path(work, "apps", "served-files", "data", "blob.bin"))

res <- shinystatic::export(apps, dest = site, clean = TRUE)
blocked <- names(Filter(function(r) identical(r$status, "blocked"), res))
if (length(blocked)) {
  message("Blocked: ", paste(blocked, collapse = ", "))
  quit(status = 1)
}
