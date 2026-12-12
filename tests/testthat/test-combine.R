# Fair coin against p = 0.7: factors 1.4 (heads) and 0.6 (tails)
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
# A bolder bet on heads: factors 1.8 and 0.2
bold <- function(x) ifelse(x == 1, 1.8, 0.2)

x <- c(1, 0, 1, 1, 0, 1)

test_that("min_process is the minimum of its components at each observation", {
  low <- min_process(product_process(lr), product_process(bold))
  update(low, new_x = x)

  expect_equal(value(low, Inf), pmin(cumprod(lr(x)), cumprod(bold(x))))
  expect_equal(value(low), min(prod(lr(x)), prod(bold(x))))
  expect_equal(value(low, Inf, log = TRUE),
               log(pmin(cumprod(lr(x)), cumprod(bold(x)))))
  expect_equal(n_obs(low), 6)
})

test_that("mean_process is the weighted mean of its components", {
  hedged <- mean_process(
    product_process(lr), product_process(bold), weights = c(0.25, 0.75)
  )
  update(hedged, new_x = x)

  expected <- 0.25 * cumprod(lr(x)) + 0.75 * cumprod(bold(x))
  expect_equal(value(hedged, Inf), expected)
  expect_equal(value(hedged), expected[6])
  expect_equal(value(hedged, Inf, log = TRUE), log(expected))
})

test_that("mean_process weights are equal by default", {
  even <- mean_process(product_process(lr), product_process(bold))
  update(even, new_x = x)
  expect_equal(value(even), (prod(lr(x)) + prod(bold(x))) / 2)
  expect_equal(even@weights, c(0.5, 0.5))
})

test_that("combined processes start where their components do", {
  low <- min_process(product_process(lr), product_process(bold))
  hedged <- mean_process(product_process(lr), product_process(bold))

  expect_identical(value(low), 1)
  expect_identical(value(hedged), 1)
  expect_identical(value(hedged, log = TRUE), 0)
  expect_identical(value(low, Inf), numeric(0))
  expect_equal(n_obs(low), 0)
})

test_that("a process shared by several components is fed once", {
  ep <- product_process(lr)
  low <- min_process(ep, stopped(ep, stopping_time = after(2)))
  update(low, new_x = c(1, 1, 1, 0, 0))

  expect_equal(n_obs(ep), 5)
  expect_equal(value(low, Inf), pmin(cumprod(lr(c(1, 1, 1, 0, 0))), 1.4^2))
})

test_that("resetting a combined process resets what is underneath", {
  a <- product_process(lr)
  b <- product_process(bold)
  low <- min_process(a, b)
  update(low, new_x = x)

  reset(low)
  expect_equal(n_obs(a), 0)
  expect_equal(n_obs(b), 0)
  expect_identical(value(low), 1)
})

test_that("components must share a clock", {
  a <- product_process(lr)
  b <- product_process(bold)
  low <- min_process(a, b)
  update(a, new_x = 1)
  expect_error(value(low), "different numbers of observations")
})

test_that("the minimum of stopped e-processes gives an intersection-union test", {
  # The first reaches 3 at observation 4 and then falls; the second reaches 3
  # only at observation 8. They are never above 3 together.
  path_a <- c(1.5, 2, 2.5, 3.5, 1, 1, 1, 1, 1)
  path_b <- c(1, 1, 1, 1, 1, 1.5, 2, 3.2, 2)
  ratios <- function(path) path / c(1, path[-length(path)])
  a <- product_process(function(x) x[, 1])
  b <- product_process(function(x) x[, 2])
  reached <- above(3)

  plain <- min_process(a, b)
  iut <- sequential_test(
    min_process(
      stopped(a, stopping_time = reached),
      stopped(b, stopping_time = reached)
    ),
    reject = reached
  )
  update(iut, new_x = cbind(ratios(path_a), ratios(path_b)))

  expect_equal(value(a, Inf), path_a)
  expect_equal(value(b, Inf), path_b)
  expect_identical(stopping_time(reached, plain), NA_integer_)
  expect_equal(decision(iut), "reject_H0")
  expect_identical(stopping_time(iut), 8L)
})

test_that("mean_process copes with values too large for the natural scale", {
  huge <- product_process(function(x) rep(exp(500), length(x)))
  small <- product_process(lr)
  hedged <- mean_process(huge, small, weights = c(0.5, 0.5))
  update(hedged, new_x = c(1, 1))

  expect_equal(value(hedged, log = TRUE), 1000 + log(0.5))
  expect_identical(stopping_time(above(1e300), hedged), 2L)
})

test_that("mean_process ignores components with zero weight", {
  infinite <- product_process(function(x) rep(Inf, length(x)))
  hedged <- mean_process(infinite, product_process(lr), weights = c(0, 1))
  update(hedged, new_x = c(1, 1))
  expect_equal(value(hedged), 1.4^2)
  expect_equal(value(hedged, log = TRUE), 2 * log(1.4))
})

test_that("an infinite component makes the mean infinite", {
  e <- function(x) c(2, Inf)[x]
  hedged <- mean_process(product_process(e), product_process(lr))
  update(hedged, new_x = c(1, 2))
  expect_equal(value(hedged, Inf), c((2 + 1.4) / 2, Inf))
  expect_equal(value(hedged, log = TRUE), Inf)
})

test_that("combined processes work for processes that are not products", {
  low <- min_process(counter(), stopped(counter(), stopping_time = after(2)))
  update(low, new_x = 1:4)
  expect_equal(value(low, Inf), c(1, 2, 2, 2))

  average <- mean_process(counter(), product_process(function(x) x))
  update(average, new_x = c(2, 3))
  expect_equal(value(average, Inf), c((1 + 2) / 2, (2 + 6) / 2))
})

test_that("combined processes check their arguments", {
  ep <- product_process(lr)
  expect_error(min_process(ep), "at least two")
  expect_error(mean_process(ep), "at least two")
  expect_error(min_process(ep, lr), "must be a process")
  expect_error(mean_process(ep, ep, weights = c(0.5, 0.6)), "sum to 1")
  expect_error(mean_process(ep, ep, weights = c(-0.5, 1.5)), "non-negative")
  expect_error(mean_process(ep, ep, weights = 1), "one per component")
})

test_that("mix_factors gives the weighted mean of the factors", {
  mixed <- mix_factors(lr, bold, weights = c(0.25, 0.75))
  expect_equal(mixed(x), 0.25 * lr(x) + 0.75 * bold(x))
  expect_equal(mix_factors(lr, bold)(x), (lr(x) + bold(x)) / 2)

  ep <- product_process(mixed)
  update(ep, new_x = x)
  expect_equal(value(ep), prod(0.25 * lr(x) + 0.75 * bold(x)))
})

test_that("mix_factors weights can follow the past", {
  following <- function(ep) {
    past <- outcomes(ep)
    share <- (sum(past) + 1) / (length(past) + 2)
    mix_factors(lr, bold, weights = c(1 - share, share))
  }
  ep <- product_process(conditional = following)
  update(ep, new_x = x)

  by_hand <- 1
  for (i in seq_along(x)) {
    share <- (sum(x[seq_len(i - 1)]) + 1) / (i - 1 + 2)
    by_hand <- by_hand * ((1 - share) * lr(x[i]) + share * bold(x[i]))
  }
  expect_equal(value(ep), by_hand)
})

test_that("mix_factors checks its arguments", {
  expect_error(mix_factors(lr), "at least two")
  expect_error(mix_factors(lr, 2), "function of a batch")
  expect_error(mix_factors(lr, batch(function(x) 1, size = 2)),
               "function of a batch")
  expect_error(mix_factors(lr, bold, weights = c(1, 1)), "sum to 1")
  expect_error(mix_factors(lr, function(x) 1)(x), "one factor per record")
})

test_that("combined processes print their components", {
  hedged <- mean_process(
    product_process(lr), product_process(bold), weights = c(0.25, 0.75)
  )
  expect_output(print(hedged), "Weighted mean of 2 processes")
  expect_output(print(hedged), "weight 0.75")
  expect_output(print(min_process(counter(), counter())),
                "Minimum of 2 processes")
})
