# Nothing that identifies the person building the gallery may reach the public
# site. Two things leak by default:
#   - local paths (gallery.yml sources, pak's RemotePkgRef), which contain the
#     user name and folder layout;
#   - DESCRIPTION's Packaged field, where R CMD build records the user name.
# Local paths stay in reports/assessment.md, which is not deployed.

home_dir <- function() normalizePath(path.expand("~"), winslash = "/", mustWork = FALSE)

# The home path as it may appear in a file: with either slash, and with escaped
# backslashes as JSON and deparse() write them.
home_needles <- function() {
  f <- path_forms(home_dir())
  unique(c(f, gsub("\\", "\\\\", f, fixed = TRUE)))
}

# A path as the public may see it: relative to the project when inside it,
# otherwise just the folder name.
public_path <- function(p) {
  if (is.null(p) || !nzchar(p)) return(p)
  p <- fwd_slashes(p)
  root <- paste0(fwd_slashes(ss_base()), "/")
  if (startsWith(p, root)) return(substring(p, nchar(root) + 1))
  if (grepl("^(/|~|[A-Za-z]:/)", p)) return(basename(p))
  p
}

public_source <- function(src) {
  if (is.null(src)) return(src)
  if (!is.null(src$path) && identical(src$type, "local")) src$path <- public_path(src$path)
  ref <- src$package$ref
  if (!is.null(ref) && startsWith(ref, "local::")) src$package$ref <- paste0("local::", public_path(sub("^local::", "", ref)))
  scrub_strings(src)
}

# Safety net for any other string: project paths become relative, other home
# paths lose the home part.
scrub_strings <- function(x) {
  if (is.character(x)) {
    for (root in path_forms(paste0(ss_base(), "/"))) x <- gsub(root, "", x, fixed = TRUE)
    for (home in path_forms(home_dir())) x <- gsub(home, "~", x, fixed = TRUE)
    return(x)
  }
  if (is.list(x)) {
    at <- attributes(x)
    x <- lapply(x, scrub_strings)
    attributes(x) <- at
  }
  x
}

# Fields of an installed package's DESCRIPTION that must not be shipped: any
# value containing the home path (pak's RemotePkgRef for local installs), and
# the user name at the end of Packaged ("<date>; <user>").
scrub_description_fields <- function(fields) {
  has_home <- Reduce(`|`, lapply(path_forms(home_dir()), function(h) grepl(h, fields, fixed = TRUE)))
  fields <- fields[!has_home]
  if (!is.na(fields["Packaged"])) fields["Packaged"] <- sub(";[^;]*$", "", fields["Packaged"])
  fields
}

# Scrub a copy of an installed package in place. R keeps DESCRIPTION twice: the
# text file and Meta/package.rds, which is what packageDescription() reads.
scrub_package_dir <- function(dir) {
  desc_file <- file.path(dir, "DESCRIPTION")
  lines <- readLines(desc_file, warn = FALSE)
  starts <- cumsum(!grepl("^[ \t]", lines))
  blocks <- split(lines, starts)
  homes <- path_forms(home_dir())
  keep <- vapply(blocks, function(b) !any(vapply(homes, function(h) any(grepl(h, b, fixed = TRUE)), logical(1))), logical(1))
  lines <- unlist(blocks[keep], use.names = FALSE)
  lines <- sub("^(Packaged:[^;]*);[^;]*$", "\\1", lines)
  writeLines(lines, desc_file)

  meta_file <- file.path(dir, "Meta", "package.rds")
  if (file.exists(meta_file)) {
    meta <- readRDS(meta_file)
    meta$DESCRIPTION <- scrub_description_fields(meta$DESCRIPTION)
    saveRDS(meta, meta_file)
  }
  left <- private_hits_in_package(dir)
  if (length(left)) stop("Could not remove local paths or the user name from ", basename(dir), ": ", paste(left, collapse = ", "))
  invisible(dir)
}

# Files of a package directory (text, .rds) that still contain the home path, plus
# DESCRIPTION if Packaged still names a user. The user name is not searched for
# elsewhere: it may legitimately appear in a maintainer's e-mail address.
private_hits_in_package <- function(dir) {
  needles <- home_needles()
  files <- list.files(dir, recursive = TRUE, full.names = TRUE)
  hits <- character()
  for (f in files) {
    found <- if (grepl("\\.rds$", f)) {
      # .rds is compressed: compare the deparsed object, byte for byte.
      txt <- tryCatch(deparse(readRDS(f)), error = function(e) character())
      any(vapply(needles, function(n) any(grepl(n, txt, fixed = TRUE, useBytes = TRUE)), logical(1)))
    } else if (grepl("\\.(rdb|rdx)$|/R/[^/.]+$", f)) {
      FALSE  # lazy-load data: code and data, checked by tests, not here
    } else {
      raw <- readBin(f, "raw", file.size(f))
      any(vapply(needles, function(n) length(grepRaw(n, raw, fixed = TRUE)) > 0, logical(1)))
    }
    if (found) hits <- c(hits, sub(paste0(dir, "/"), "", f, fixed = TRUE))
  }
  packaged <- read.dcf(file.path(dir, "DESCRIPTION"), fields = "Packaged")[1, 1]
  if (!is.na(packaged) && grepl(";", packaged)) hits <- c(hits, "DESCRIPTION (Packaged)")
  unique(hits)
}

# Fails the build if any text file under the public site contains the home path.
check_public_privacy <- function(public_dir) {
  needles <- home_needles()
  text_ext <- "\\.(json|html|js|mjs|css|R|r|txt|md|csv|yml|yaml|svg)$"
  files <- list.files(public_dir, pattern = text_ext, recursive = TRUE, full.names = TRUE)
  bad <- files[vapply(files, function(f) {
    raw <- readBin(f, "raw", file.size(f))
    any(vapply(needles, function(n) length(grepRaw(n, raw, fixed = TRUE)) > 0, logical(1)))
  }, logical(1))]
  if (length(bad)) {
    stop("Local paths would be published in: ", paste(sub(paste0(public_dir, "/"), "", bad, fixed = TRUE), collapse = ", "),
         ". Remove them from the app (they also break in the browser) or from _shinystatic.yml (gallery.yml in the gallery).")
  }
  invisible(TRUE)
}
