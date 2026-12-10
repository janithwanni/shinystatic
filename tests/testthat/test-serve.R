test_that("the static server answers ranges, directories and a base path", {
  root <- withr::local_tempdir()
  dir.create(file.path(root, "app"))
  writeLines("<p>hi</p>", file.path(root, "app", "index.html"))
  writeBin(as.raw(0:99), file.path(root, "app", "x.jar"))
  req <- function(path, range = NULL) list(PATH_INFO = path, HTTP_RANGE = range)

  r <- static_response(root, "", req("/app/x.jar", "bytes=10-19"))
  expect_equal(r$status, 206L)
  expect_equal(r$body, as.raw(10:19))
  expect_equal(r$headers[["Content-Range"]], "bytes 10-19/100")
  expect_equal(static_response(root, "", req("/app/x.jar", "bytes=-5"))$body, as.raw(95:99))
  expect_equal(static_response(root, "", req("/app/x.jar", "bytes=90-"))$body, as.raw(90:99))
  expect_equal(static_response(root, "", req("/app/x.jar", "bytes=200-"))$status, 416L)

  full <- static_response(root, "", req("/app/x.jar"))
  expect_equal(full$status, 200L)
  expect_equal(full$headers[["Content-Type"]], "application/java-archive")

  expect_equal(static_response(root, "", req("/app"))$headers$Location, "/app/")
  expect_equal(static_response(root, "", req("/app/"))$body[["file"]], file.path(root, "app", "index.html"))
  expect_equal(static_response(root, "", req("/nope"))$status, 404L)
  expect_equal(static_response(root, "", req("/app/../../etc/passwd"))$status, 403L)

  # Under a GitHub Pages style base path.
  expect_equal(static_response(root, "/repo", req("/app/"))$status, 404L)
  expect_equal(static_response(root, "/repo", req("/repo/app/x.jar"))$status, 200L)
  expect_equal(static_response(root, "/repo", req("/repo/app"))$headers$Location, "/repo/app/")
  expect_equal(url_prefix("/repo/"), "/repo")
  expect_equal(url_prefix("/"), "")
})

test_that("HEAD gets a GET's headers and no body, so the connection stays usable", {
  # httpuv sends a file body even for HEAD, and the browser then fails the next
  # response on that connection: a lazily loaded data file (HEAD, then GET) broke.
  root <- withr::local_tempdir()
  writeBin(as.raw(0:99), file.path(root, "x.bin"))
  head <- function(range = NULL) static_response(root, "", list(PATH_INFO = "/x.bin", REQUEST_METHOD = "HEAD", HTTP_RANGE = range))
  r <- head()
  expect_equal(r$status, 200L)
  expect_equal(r$body, raw(0))
  expect_equal(r$headers[["Content-Length"]], "100")
  expect_equal(r$headers[["Accept-Ranges"]], "bytes")
  r <- head("bytes=10-19")
  expect_equal(r$status, 206L)
  expect_equal(r$body, raw(0))
  expect_equal(r$headers[["Content-Length"]], "10")
  expect_equal(r$headers[["Content-Range"]], "bytes 10-19/100")
  # GET is unchanged: the file itself.
  get <- static_response(root, "", list(PATH_INFO = "/x.bin", REQUEST_METHOD = "GET"))
  expect_equal(get$body[["file"]], file.path(root, "x.bin"))
})
