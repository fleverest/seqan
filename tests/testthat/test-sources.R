test_that("VectorSource slices a vector", {
  x <- c(4, 2, 1, 5, 3)
  src <- VectorSource(x)

  expect_equal(get_length(src), 5)
  expect_equal(get_n(src, from = 1, n = 3), c(4, 2, 1))
  expect_equal(get_n(src, from = 4, n = 10), c(5, 3))
  expect_equal(get_rest(src, from = 3), c(1, 5, 3))
})

test_that("VectorSource sees data appended after creation", {
  x <- 1:3
  src <- VectorSource(x)
  x <- c(x, 4:5)

  expect_equal(get_length(src), 5)
  expect_equal(get_rest(src, from = 4), 4:5)
})

test_that("VectorSource accepts a name given as a string", {
  x <- 1:3
  expect_equal(get_rest(VectorSource("x"), from = 1), 1:3)
})

test_that("VectorSource accepts an expression", {
  l <- list(d = c(1.5, 2.5))
  src <- VectorSource(l$d)

  expect_equal(get_rest(src, from = 1), c(1.5, 2.5))
  l$d <- c(l$d, 3.5)
  expect_equal(get_rest(src, from = 3), 3.5)
})

test_that("VectorSource finds vectors in enclosing environments", {
  x <- 1:3
  make_source <- function() VectorSource(x)

  expect_equal(get_rest(make_source(), from = 1), 1:3)
})

test_that("VectorSource rejects what it cannot evaluate to a vector", {
  expect_error(VectorSource(no_such_variable), "no_such_variable")
  expect_error(VectorSource(mean), "not a vector")
})

test_that("TextFileSource reads the requested lines as numbers", {
  path <- withr::local_tempfile(lines = c("4", "2.5", "1", "5", "3"))
  src <- TextFileSource(path)

  expect_equal(get_length(src), 5)
  expect_equal(get_n(src, from = 2, n = 2), c(2.5, 1))
  expect_equal(get_n(src, from = 4, n = 10), c(5, 3))
  expect_equal(get_rest(src, from = 3), c(1, 5, 3))
})

test_that("TextFileSource keeps one record per line", {
  path <- withr::local_tempfile(lines = c("1", "", "3"))
  src <- TextFileSource(path)

  expect_equal(get_rest(src, from = 1), c(1, NA, 3))
  expect_equal(get_n(src, from = 3, n = 1), 3)
})

test_that("sources agree on out-of-range requests", {
  x <- c(1, 2, 3)
  path <- withr::local_tempfile(lines = as.character(x))
  sources <- list(VectorSource(x), TextFileSource(path))

  for (src in sources) {
    # Past the end: empty, of the same type as the data
    expect_identical(get_rest(src, from = 4), numeric(0))
    expect_identical(get_n(src, from = 4, n = 2), numeric(0))

    expect_error(get_rest(src, from = 0), "'from'")
    expect_error(get_n(src, from = 0, n = 1), "'from'")
    expect_error(get_n(src, from = 1, n = 0), "'n'")
  }
})

test_that("TextFileSource counts lines without relying on a final newline", {
  path <- withr::local_tempfile()
  count <- function(text) {
    writeBin(charToRaw(text), path)
    get_length(TextFileSource(path))
  }

  expect_equal(count(""), 0)
  expect_equal(count("1\n2\n3\n"), 3)
  expect_equal(count("1\n2\n3"), 3)
  expect_equal(count("1\n\n3\n"), 3)
  expect_equal(count("1\r\n2\r\n"), 2)
})

test_that("line counting works across chunk boundaries", {
  path <- withr::local_tempfile(lines = as.character(1:100))
  expect_equal(count_lines(path, chunk_size = 7), 100)
})
