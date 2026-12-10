test_that("Counter has an empty history before any update", {
  counter <- Counter()

  expect_identical(value(counter), integer(0))
  expect_identical(n_obs(counter), 0L)
  expect_false(is_stopped(counter))
})

test_that("Counter counts directly fed data", {
  counter <- Counter()
  update(counter, new_x = c(2, 1, 7))
  update(counter, new_x = c(-1, 5))

  expect_equal(value(counter), 5)
  expect_equal(value(counter, Inf), 1:5)
  expect_equal(n_obs(counter), 5)

  reset(counter)
  expect_identical(value(counter), integer(0))
  expect_identical(n_obs(counter), 0L)
})

test_that("Counter counts data from a stream", {
  x <- c(4, 2, 1)
  counter <- Counter(Stream(VectorSource(x)))

  update(counter)
  expect_equal(n_obs(counter), 3)
  x <- c(x, 8, 9)
  update(counter)
  expect_equal(n_obs(counter), 5)
})

test_that("update needs data from somewhere", {
  expect_error(update(Counter()), "new_x")
})
