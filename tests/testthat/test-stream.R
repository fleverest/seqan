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

test_that("fetch advances by rows for tabular data", {
  counts <- rbind(c(3, 1), c(2, 2))
  s <- stream(vector_source(counts))

  expect_equal(fetch(s), counts)
  expect_equal(dim(fetch(s)), c(0L, 2L))

  counts <- rbind(counts, c(0, 4), c(1, 3))
  expect_equal(fetch(s), rbind(c(0, 4), c(1, 3)))
  expect_equal(dim(fetch(s)), c(0L, 2L))
})

test_that("the cursor counts records before they are transformed", {
  # Each row becomes a single number, so the transformed batch is shorter
  # than the number of cells and a different shape from the rows
  counts <- rbind(c(3, 1), c(2, 2), c(0, 4))
  shares <- stream(
    vector_source(counts),
    transform_records = function(x) x[, 1] / rowSums(x)
  )

  expect_equal(fetch(shares), c(0.75, 0.5, 0))
  counts <- rbind(counts, c(1, 3))
  expect_equal(fetch(shares), 0.25)

  ballots <- data.frame(id = 1:3, vote = c("a", "b", "a"))
  for_a <- stream(
    vector_source(ballots),
    transform_records = function(x) as.numeric(x$vote == "a")
  )
  expect_equal(fetch(for_a), c(1, 0, 1))
  expect_identical(fetch(for_a), numeric(0))
})
