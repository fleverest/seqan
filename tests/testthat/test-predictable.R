test_that("data and running summaries of data are not predictable", {
  x <- observations()
  expect_false(predictable(x))
  expect_false(predictable(running_sum(x)))
  expect_false(predictable(running_mean(x)))
  expect_false(predictable(remaining_mean(x, pop_size = 10, pop_mean = 0.5)))
  expect_false(predictable(combine(\(x) x + 1, x)))
  expect_false(predictable(running(x, \(s, x) s + x, start = 0)))
  # Summaries fed data directly
  expect_false(predictable(running_mean()))
  expect_false(predictable(remaining_mean(pop_size = 10, pop_mean = 0.5)))
  expect_false(predictable(product_process(\(x) x)))
})

test_that("a lag is predictable, and so is a count", {
  x <- observations()
  expect_true(predictable(lag(x)))
  expect_true(predictable(lag(x, k = 3)))
  expect_true(predictable(lag(running_mean(x))))
  expect_true(predictable(counter(x)))
  expect_true(predictable(counter()))
})

test_that("processes built from predictable ones are predictable", {
  x <- observations()
  before <- lag(running_sum(x))
  seen <- lag(counter(x))
  guess <- combine(\(s, n) (1 + s) / (2 + n), before, seen, vectorised = TRUE)
  expect_true(predictable(guess))
  expect_true(predictable(running(before, \(a, b) max(a, b), start = 0)))
  expect_true(predictable(running_mean(before)))
  expect_true(predictable(product_process(guess)))
  expect_true(predictable(stopped(guess, stopping_time = above(0.9))))
  expect_true(predictable(min_process(guess, before)))
  expect_true(predictable(mean_process(guess, before)))
})

test_that("one unlagged input is enough to lose predictability", {
  x <- observations()
  guess <- lag(running_mean(x))
  bet <- combine(\(x, p) ifelse(x == 1, p, 1 - p) / 0.5, x, guess)
  expect_false(predictable(bet))
  expect_false(predictable(product_process(bet)))
  expect_false(predictable(min_process(guess, running_mean(x))))
  expect_false(predictable(stopped(product_process(bet), stopping_time = above(20))))
  # A product scoring a predictable process with a function is not shown to be
  expect_false(predictable(product_process(\(x) x, x = guess)))
})

test_that("the estimator of an ALPHA martingale is predictable", {
  x <- observations()
  total <- lag(running_sum(x))
  seen <- lag(counter(x))
  var <- lag(running_variance(x))
  m <- lag(remaining_mean(x, pop_size = 100, pop_mean = 0.5))
  eta <- combine(
    \(total, seen, var, m) pmax((50 + total) / (100 + seen), m),
    total, seen, var, m, vectorised = TRUE
  )
  expect_true(predictable(eta))
  expect_true(predictable(m))
  expect_false(predictable(combine(\(x, m, eta) x * eta / m, x, m, eta)))
})
