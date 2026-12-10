fake_index <- function(...) {
  rows <- list(...)
  m <- do.call(rbind, lapply(rows, function(r) c(Package = r[[1]], Version = r[[2]], SHA256 = r[[3]])))
  rownames(m) <- m[, "Package"]
  m
}

test_that("a package's own universe comes before the configured ones", {
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "gh"))
  writeLines(c("Package: gh", "Version: 1.0", "RemoteType: github", "RemoteUsername: SomeOrg"), file.path(lib, "gh", "DESCRIPTION"))
  withr::local_options(shinystatic.lib = lib)
  cfg <- list(universes = list("https://cran.r-universe.dev"))
  expect_equal(universe_repos("gh", cfg), c("https://someorg.r-universe.dev", "https://cran.r-universe.dev"))
  expect_equal(universe_repos("other", cfg), "https://cran.r-universe.dev")
})

test_that("only a build of the installed version is used", {
  lib <- withr::local_tempdir()
  dir.create(file.path(lib, "cpkg"))
  writeLines(c("Package: cpkg", "Version: 1.2-0"), file.path(lib, "cpkg", "DESCRIPTION"))
  withr::local_options(shinystatic.lib = lib)
  cfg <- list(r_minor = "4.6", universes = list("https://a.r-universe.dev", "https://b.r-universe.dev"))
  indexes <- list(`https://a.r-universe.dev` = fake_index(list("cpkg", "1.1.0", "aa")),
                  `https://b.r-universe.dev` = fake_index(list("cpkg", "1.2.0", "bb")))
  local_mocked_bindings(universe_index = function(repo, cfg) indexes[[repo]])
  found <- universe_lookup("cpkg", cfg)
  expect_true(found$ok)
  expect_equal(found$repo, "https://b.r-universe.dev")
  expect_equal(found$url, "https://b.r-universe.dev/bin/emscripten/contrib/4.6/cpkg_1.2.0.tgz")
  expect_equal(found$sha256, "bb")

  indexes[[2]] <- NULL
  miss <- universe_lookup("cpkg", cfg)
  expect_false(miss$ok)
  expect_match(miss$why, "no build of version 1.2-0 \\(a.r-universe.dev has 1.1.0\\)")
})

test_that("a download is checked against its SHA256", {
  f <- withr::local_tempfile(lines = "hello")
  expect_true(sha256_ok(f, cli::hash_file_sha256(f)))
  expect_false(sha256_ok(f, strrep("0", 64)))
  expect_true(sha256_ok(f, NA))
})

test_that("a compiled package R-universe builds is shipped from there, not built", {
  skip_if_not(nzchar(system.file(package = "jsonlite", lib.loc = project_lib())), "jsonlite not installed")
  withr::local_options(shinystatic.wasm_build = FALSE)
  v <- as.character(utils::packageVersion("jsonlite", lib.loc = project_lib()))
  local_mocked_bindings(universe_build = function(...) list(ok = TRUE, repo = "https://cran.r-universe.dev", version = v, tgz = "x.tgz"),
                        wasm_build_lookup = function(...) stop("Docker should not be asked"))
  info <- local_build_info("jsonlite", list(r_minor = "4.6"))
  expect_true(info$ok)
  expect_equal(info[c("kind", "source", "version", "tgz")], list(kind = "wasm-build", source = "r-universe", version = v, tgz = "x.tgz"))
})

test_that("a build that needs symbols webR lacks is refused", {
  local_mocked_bindings(
    universe_lookup = function(...) list(ok = TRUE, repo = "https://cran.r-universe.dev", version = "1.0", sha256 = NA, url = "u"),
    universe_download = function(...) "pkg.tgz",
    webr_provided_symbols = function(...) c("Rf_error", "malloc"),
    wasm_unresolved = function(tgz, provided) "dixonr_ (pkg.so)"
  )
  b <- universe_build("pkg", list(r_minor = "4.6"))
  expect_false(b$ok)
  expect_match(b$why, "cannot load in webR: it needs dixonr_ \\(pkg.so\\)")
})

test_that("the WebAssembly reader lists a module's imports and exports", {
  # A hand-made module: imports env.f (func), GOT.mem.d (global); exports "g".
  mod <- as.raw(c(0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00,
                  0x01, 0x04, 0x01, 0x60, 0x00, 0x00,                      # type: () -> ()
                  0x02, 0x16, 0x02,                                        # import section (22 bytes), 2 entries
                  0x03, 0x65, 0x6e, 0x76, 0x01, 0x66, 0x00, 0x00,          # env.f func type 0
                  0x07, 0x47, 0x4f, 0x54, 0x2e, 0x6d, 0x65, 0x6d, 0x01, 0x64, 0x03, 0x7f, 0x01,  # GOT.mem.d global i32 mut
                  0x07, 0x05, 0x01, 0x01, 0x67, 0x00, 0x00))               # export "g" func 0
  f <- withr::local_tempfile(fileext = ".wasm")
  writeBin(mod, f)
  s <- wasm_symbols(f)
  expect_equal(s$imports$module, c("env", "GOT.mem"))
  expect_equal(s$imports$name, c("f", "d"))
  expect_equal(s$imports$kind, c("func", "global"))
  expect_equal(s$exports, "g")
})
