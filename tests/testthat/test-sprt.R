# Bernoulli LLR for p1 = 0.7 against p0 = 0.5
llr_fn <- function(x) x * log(0.7 / 0.5) + (1 - x) * log(0.3 / 0.5)

test_that("SPRT is a sequential test of the likelihood ratio process", {
  test <- sprt(llr_fn, alpha = 0.05, beta = 0.1)

  expect_true(S7::S7_inherits(test, sequential_test))
  expect_true(S7::S7_inherits(test@process, product_process))
  expect_error(sprt(llr_fn, alpha = 0), "alpha")
  expect_error(sprt(llr_fn, beta = 1), "beta")
})

test_that("SPRT thresholds follow Wald's approximations", {
  # With alpha = 0.05 and beta = 0.1 the boundaries are A = 0.1 / 0.95 and
  # B = 0.9 / 0.05 = 18. Likelihood ratios of exactly A and B must stop.
  step <- function(x) log(c(18, 0.1 / 0.95, 17.99, 0.106)[x])

  at_upper <- sprt(step, alpha = 0.05, beta = 0.1)
  update(at_upper, new_x = 1)
  expect_equal(decision(at_upper), "reject_H0")

  at_lower <- sprt(step, alpha = 0.05, beta = 0.1)
  update(at_lower, new_x = 2)
  expect_equal(decision(at_lower), "accept_H0")

  inside <- sprt(step, alpha = 0.05, beta = 0.1)
  update(inside, new_x = 3)
  expect_equal(decision(inside), "continue")
  reset(inside)
  update(inside, new_x = 4)
  expect_equal(decision(inside), "continue")
})

test_that("SPRT continues while the LLR is between the boundaries", {
  test <- sprt(llr_fn)
  update(test, new_x = c(1, 0, 1))

  expect_equal(decision(test), "continue")
  expect_false(is_stopped(test))
  expect_identical(stopping_time(test), NA_integer_)
  expect_equal(value(test, log = TRUE), sum(llr_fn(c(1, 0, 1))))
  expect_equal(value(test, Inf, log = TRUE), cumsum(llr_fn(c(1, 0, 1))))
  expect_equal(value(test), exp(sum(llr_fn(c(1, 0, 1)))))
  expect_equal(n_obs(test), 3)
})

test_that("SPRT records a boundary crossed mid-batch", {
  # log(19) / log(1.4) = 8.75, so nine successes cross the upper boundary
  test <- sprt(llr_fn)
  update(test, new_x = c(rep(1, 9), rep(0, 20)))

  expect_equal(decision(test), "reject_H0")
  expect_true(is_stopped(test))
  expect_equal(stopping_time(test), 9)
  # The later failures bring the ratio back down, but the decision stands
  expect_lt(value(test), 19)
})

test_that("SPRT stopping time counts observations from earlier batches", {
  test <- sprt(llr_fn)
  update(test, new_x = rep(1, 5))
  update(test, new_x = rep(1, 5))

  expect_equal(stopping_time(test), 9)
})

test_that("SPRT accepts H0 at the lower boundary", {
  # log(1 / 19) / log(0.6) = 5.76, so six failures cross the lower boundary
  test <- sprt(llr_fn)
  update(test, new_x = rep(0, 10))

  expect_equal(decision(test), "accept_H0")
  expect_equal(stopping_time(test), 6)
})

test_that("SPRT keeps its first decision after stopping", {
  test <- sprt(llr_fn)
  update(test, new_x = rep(1, 9))
  update(test, new_x = rep(0, 40))

  expect_equal(decision(test), "reject_H0")
  expect_equal(stopping_time(test), 9)
  expect_equal(n_obs(test), 49)
})

test_that("SPRT reset clears the test and rewinds its stream", {
  x <- rep(1, 9)
  test <- sprt(llr_fn, stream = stream(vector_source(x)))
  update(test)
  expect_equal(decision(test), "reject_H0")

  reset(test)
  expect_equal(decision(test), "continue")
  expect_identical(stopping_time(test), NA_integer_)
  expect_equal(n_obs(test), 0)
  expect_identical(value(test, log = TRUE), 0)
  expect_identical(value(test, Inf), numeric(0))

  update(test)
  expect_equal(stopping_time(test), 9)
})

test_that("SPRT needs a vectorised log-likelihood ratio", {
  not_vectorised <- function(x) if (x[1] == 1) log(1.4) else log(0.6)
  expect_error(
    update(sprt(not_vectorised), new_x = c(1, 0, 1)),
    "vectorised"
  )
})

test_that("SPRT is absorbed by an infinite log-likelihood ratio", {
  test <- sprt(function(x) c(0.1, Inf, -Inf)[x])
  update(test, new_x = c(1, 2, 3, 1))

  expect_equal(value(test, Inf, log = TRUE), c(0.1, Inf, Inf, Inf))
  expect_equal(decision(test), "reject_H0")
  expect_equal(stopping_time(test), 2)
})

test_that("SPRT uses the log-likelihood ratio as given", {
  # exp() of this overflows, so the log form must be used directly
  test <- sprt(function(x) rep(800, length(x)), alpha = 0.05, beta = 0.05)
  update(test, new_x = c(1, 1))
  expect_equal(value(test, Inf, log = TRUE), c(800, 1600))
})

test_that("SPRT updates silently", {
  test <- sprt(llr_fn)
  expect_silent(update(test, new_x = rep(1, 9)))
  expect_silent(update(test, new_x = rep(1, 9)))
})

test_that("SPRT starts with a likelihood ratio of one", {
  test <- sprt(llr_fn)
  expect_identical(value(test), 1)
  expect_identical(value(test, log = TRUE), 0)
  expect_identical(value(test, Inf), numeric(0))
})
