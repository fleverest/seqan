test_that("fetch returns only unseen records", {
  x <- c(0, 1, 0)
  stream <- Stream(VectorSource(x), transform_records = function(x) x + 1)

  expect_equal(fetch(stream), c(1, 2, 1))
  x <- c(x, 5)
  expect_equal(fetch(stream), 6)
})

test_that("fetch transforms an empty batch too", {
  x <- c("a", "b")
  stream <- Stream(VectorSource(x), transform_records = toupper)

  expect_equal(fetch(stream), c("A", "B"))
  # Nothing new: empty, but still of the transformed type
  expect_identical(fetch(stream), character(0))

  y <- 1:2
  halves <- Stream(VectorSource(y), transform_records = function(x) x / 2)
  fetch(halves)
  expect_identical(fetch(halves), numeric(0))
})

test_that("fetch reads the source once per call", {
  x <- 1:3
  n_reads <- 0L
  counted <- function() {
    n_reads <<- n_reads + 1L
    x
  }
  stream <- Stream(VectorSource(counted()))
  n_reads <- 0L # the constructor's check

  fetch(stream)
  expect_equal(n_reads, 1L)
})

test_that("reset rewinds a stream", {
  x <- 1:3
  stream <- Stream(VectorSource(x))

  fetch(stream)
  reset(stream)
  expect_equal(fetch(stream), 1:3)
})
