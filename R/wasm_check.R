# Will a package's WebAssembly library load in this webR?
#
# webR loads a package's libs/*.so as an Emscripten side module. Data symbols it
# imports (GOT.mem) and function addresses (GOT.func) must be found when it
# loads, in the library itself or in webR (R.wasm, libRblas.so, libRlapack.so),
# or loading fails with "could not load dynamic lib ... reading 'value'". Plain
# function imports are resolved later, when called, so they are not checked.
#
# Found 2026-12-10: R-universe's build of dixonTest 1.0.4 (Fortran) imports the
# COMMON block dixonr_ from GOT.mem and defines it nowhere, so it cannot load;
# its build of jsonlite and repo.r-wasm.org's quadprog pass.

# Imports and exports of a WebAssembly module, read from its import (2) and
# export (7) sections. Returns list(imports = data.frame(module, name, kind), exports).
wasm_symbols <- function(file) {
  b <- readBin(file, "raw", file.size(file))
  if (length(b) < 8 || !identical(b[1:4], as.raw(c(0x00, 0x61, 0x73, 0x6d)))) stop(file, " is not a WebAssembly module")
  pos <- 9L
  leb <- function() {
    v <- 0
    shift <- 0
    repeat {
      byte <- as.integer(b[pos])
      pos <<- pos + 1L
      v <- v + bitwAnd(byte, 127L) * 2^shift
      if (byte < 128L) break
      shift <- shift + 7
    }
    v
  }
  name <- function() {
    n <- leb()
    s <- if (n > 0) rawToChar(b[pos:(pos + n - 1L)]) else ""
    pos <<- pos + as.integer(n)
    s
  }
  byte <- function() {
    v <- as.integer(b[pos])
    pos <<- pos + 1L
    v
  }
  limits <- function() {
    flags <- byte()
    leb()
    if (bitwAnd(flags, 1L)) leb()
  }
  kinds <- c("func", "table", "memory", "global", "tag")
  imports <- list()
  exports <- character()
  while (pos <= length(b)) {
    id <- byte()
    size <- leb()
    end <- pos + as.integer(size)
    if (id == 2L) {
      for (k in seq_len(leb())) {
        mod <- name()
        nm <- name()
        kind <- byte()
        switch(kind + 1L,
          leb(),                        # func: type index
          { byte(); limits() },         # table: reference type, limits
          limits(),                     # memory
          { byte(); byte() },           # global: value type, mutability
          { byte(); leb() }             # tag: attribute, type index
        )
        imports[[length(imports) + 1L]] <- c(mod, nm, kinds[kind + 1L])
      }
    } else if (id == 7L) {
      n <- leb()
      exports <- character(n)
      for (k in seq_len(n)) {
        exports[k] <- name()
        byte()
        leb()
      }
    }
    pos <- end
  }
  imp <- if (length(imports)) do.call(rbind, imports) else matrix(character(), 0, 3)
  list(imports = data.frame(module = imp[, 1], name = imp[, 2], kind = imp[, 3], stringsAsFactors = FALSE),
       exports = exports)
}

.webr_symbols <- new.env(parent = emptyenv())

# Everything webR itself exports to the libraries it loads.
webr_provided_symbols <- function(cfg = read_config()) {
  webr <- file.path(shinylive_assets_dir(cfg), "shinylive", "webr")
  if (!is.null(.webr_symbols[[webr]])) return(.webr_symbols[[webr]])
  files <- file.path(webr, c("R.wasm", "libRblas.so", "libRlapack.so"))
  files <- files[file.exists(files)]
  if (!length(files)) return(NULL)
  syms <- unique(unlist(lapply(files, function(f) wasm_symbols(f)$exports)))
  .webr_symbols[[webr]] <- syms
  syms
}

# The symbols each libs/*.so in a package .tgz needs at load time and that
# neither it nor webR provides. character() means it will load.
wasm_unresolved <- function(tgz, provided) {
  tmp <- tempfile("wasm-check-")
  on.exit(unlink(tmp, recursive = TRUE))
  dir.create(tmp)
  files <- suppressWarnings(utils::untar(tgz, list = TRUE, tar = "internal"))
  libs <- grep("^[^/]+/libs/[^/]+\\.so$", files, value = TRUE)
  if (!length(libs)) return(character())
  suppressWarnings(utils::untar(tgz, files = libs, exdir = tmp, tar = "internal"))
  out <- character()
  for (lib in libs) {
    s <- wasm_symbols(file.path(tmp, lib))
    need <- s$imports[s$imports$module %in% c("GOT.mem", "GOT.func"), ]
    miss <- setdiff(need$name, c(s$exports, provided))
    if (length(miss)) out <- c(out, sprintf("%s (%s)", paste(miss, collapse = ", "), basename(lib)))
  }
  out
}
