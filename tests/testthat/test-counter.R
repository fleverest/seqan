test_that("counter starts at zero with an empty history", {
  n_seen <- counter()

  expect_identical(value(n_seen), 0L)
  expect_identical(value(n_seen, Inf), integer(0))
  expect_identical(n_obs(n_seen), 0L)
})

test_that("counter counts directly fed data", {
  n_seen <- counter()
  update(n_seen, new_x = c(2, 1, 7))
  update(n_seen, new_x = c(-1, 5))

  expect_equal(value(n_seen), 5)
  expect_equal(value(n_seen, Inf), 1:5)
  expect_equal(n_obs(n_seen), 5)

  reset(n_seen)
  expect_identical(value(n_seen), 0L)
  expect_identical(value(n_seen, Inf), integer(0))
  expect_identical(n_obs(n_seen), 0L)
})

test_that("counter counts data from a stream", {
  x <- c(4, 2, 1)
  n_seen <- counter(stream(vector_source(x)))

  update(n_seen)
  expect_equal(n_obs(n_seen), 3)
  x <- c(x, 8, 9)
  update(n_seen)
  expect_equal(n_obs(n_seen), 5)
})

test_that("update needs data from somewhere", {
  expect_error(update(counter()), "new_x")
})

test_that("counter counts the rows of tabular data", {
  n_seen <- counter()
  update(n_seen, new_x = rbind(c(3, 1), c(2, 2), c(0, 4)))
  update(n_seen, new_x = data.frame(a = 1:2, b = 3:4))

  expect_equal(value(n_seen), 5)
  expect_equal(value(n_seen, Inf), 1:5)

  counts <- rbind(c(3, 1), c(2, 2))
  streamed <- counter(stream(vector_source(counts)))
  update(streamed)
  counts <- rbind(counts, c(0, 4))
  update(streamed)
  expect_equal(n_obs(streamed), 3)
})
