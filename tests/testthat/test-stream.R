test_that("fetch returns only unseen records", {
  x <- c(0, 1, 0)
  s <- stream(vector_source(x), transform_records = function(x) x + 1)

  expect_equal(fetch(s), c(1, 2, 1))
  x <- c(x, 5)
  expect_equal(fetch(s), 6)
})

test_that("fetch transforms an empty batch too", {
  x <- c("a", "b")
  s <- stream(vector_source(x), transform_records = toupper)

  expect_equal(fetch(s), c("A", "B"))
  # Nothing new: empty, but still of the transformed type
  expect_identical(fetch(s), character(0))

  y <- 1:2
  halves <- stream(vector_source(y), transform_records = function(x) x / 2)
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
  s <- stream(vector_source(counted()))
  n_reads <- 0L # the constructor's check

  fetch(s)
  expect_equal(n_reads, 1L)
})

test_that("reset rewinds a stream", {
  x <- 1:3
  s <- stream(vector_source(x))

  fetch(s)
  reset(s)
  expect_equal(fetch(s), 1:3)
})
