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
  expect_null(r$body)
  expect_equal(r$headers[["Content-Length"]], "100")
  expect_equal(r$headers[["Accept-Ranges"]], "bytes")
  r <- head("bytes=10-19")
  expect_equal(r$status, 206L)
  expect_null(r$body)
  expect_equal(r$headers[["Content-Length"]], "10")
  expect_equal(r$headers[["Content-Range"]], "bytes 10-19/100")
  # GET is unchanged: the file itself.
  get <- static_response(root, "", list(PATH_INFO = "/x.bin", REQUEST_METHOD = "GET"))
  expect_equal(get$body[["file"]], file.path(root, "x.bin"))
})

test_that("a HEAD then a GET on one connection both arrive intact, gzip accepted", {
  # httpuv gzips any response when the request accepts gzip, as browsers'
  # always do: a HEAD answer then carried a chunked body, and the GET sent next
  # on the same connection failed (ERR_INVALID_HTTP_RESPONSE in Chrome).
  root <- withr::local_tempdir()
  writeBin(as.raw(0:99), file.path(root, "x.bin"))
  port <- httpuv::randomPort()
  srv <- httpuv::startServer("127.0.0.1", port, list(call = function(req) static_response(root, "", req)))
  withr::defer(httpuv::stopServer(srv))
  con <- socketConnection("127.0.0.1", port, blocking = FALSE, open = "r+b")
  withr::defer(close(con))
  exchange <- function(method, close = FALSE) {
    writeBin(charToRaw(paste0(
      method, " /x.bin HTTP/1.1\r\nHost: localhost\r\nAccept-Encoding: gzip, deflate, br\r\n",
      if (close) "Connection: close\r\n", "\r\n")), con)
    got <- raw(0)
    for (i in 1:50) {
      httpuv::service(20)
      got <- c(got, readBin(con, "raw", 1e5))
    }
    got
  }
  head <- exchange("HEAD")
  end <- grepRaw("\r\n\r\n", head, fixed = TRUE)
  head_text <- rawToChar(head[seq_len(end + 3)])
  expect_match(head_text, "Content-Length: 100\r\n", fixed = TRUE)
  expect_no_match(head_text, "Transfer-Encoding|Content-Encoding: gzip")
  # Nothing after the HEAD answer's blank line: no body to corrupt the next response.
  expect_equal(length(head), end + 3)

  # The next response on the connection starts cleanly.
  get <- exchange("GET", close = TRUE)
  expect_match(rawToChar(get[1:12]), "^HTTP/1.1 200")
})

test_that("no response names a Content-Encoding it doesn't use", {
  # CheerpJ refuses a range response with any Content-Encoding header, even
  # identity ("compressed partial data"), and rJava apps then fail.
  root <- withr::local_tempdir()
  writeBin(as.raw(0:99), file.path(root, "x.jar"))
  for (range in list(NULL, "bytes=10-19")) for (method in c("GET", "HEAD")) {
    r <- static_response(root, "", list(PATH_INFO = "/x.jar", REQUEST_METHOD = method, HTTP_RANGE = range))
    expect_false("Content-Encoding" %in% names(r$headers))
  }
})
