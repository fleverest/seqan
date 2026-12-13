# Fair coin against p = 0.7: factors 1.4 (heads) and 0.6 (tails)
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5

test_that("a stopped process follows the original, then stays put", {
  x <- c(1, 1, 1, 0, 0, 1)
  ep <- product_process(lr)
  frozen <- stopped(ep, stopping_time = above(2.5))  # 1.4^3 = 2.744
  update(ep, new_x = x)

  full <- cumprod(lr(x))
  expect_equal(value(ep, Inf), full)
  expect_equal(value(frozen, Inf), c(full[1:3], rep(full[3], 3)))
  expect_equal(value(frozen), full[3])
  expect_equal(value(frozen, 2), rep(full[3], 2))
  expect_equal(n_obs(frozen), 6)
})

test_that("a stopped process is the original until the stopping time", {
  ep <- product_process(lr)
  frozen <- stopped(ep, stopping_time = above(100))
  update(ep, new_x = c(1, 0, 1))

  expect_equal(value(frozen, Inf), value(ep, Inf))
  expect_equal(value(frozen), value(ep))
})

test_that("a stopped process starts where the original does", {
  frozen <- stopped(product_process(lr), stopping_time = above(2))
  expect_identical(value(frozen), 1)
  expect_identical(value(frozen, log = TRUE), 0)
  expect_identical(value(frozen, Inf), numeric(0))
  expect_equal(n_obs(frozen), 0)
})

test_that("a stopped process understands the log scale", {
  x <- c(1, 1, 1, 0)
  ep <- product_process(lr)
  frozen <- stopped(ep, stopping_time = after(2))
  update(ep, new_x = x)

  expect_equal(value(frozen, log = TRUE), 2 * log(1.4))
  expect_equal(value(frozen, Inf, log = TRUE), log(1.4) * c(1, 2, 2, 2))
})

test_that("updating a stopped process updates the original", {
  ep <- product_process(lr)
  frozen <- stopped(ep, stopping_time = after(2))
  expect_invisible(update(frozen, new_x = c(1, 1, 1)))

  expect_equal(n_obs(ep), 3)
  expect_equal(value(ep), 1.4^3)
  expect_equal(value(frozen), 1.4^2)

  reset(frozen)
  expect_equal(n_obs(ep), 0)
})

test_that("stopping works for any process and any rule", {
  n_seen <- counter()
  frozen <- stopped(n_seen, stopping_time = above(3) | after(10))
  update(frozen, new_x = 1:6)
  expect_equal(value(frozen, Inf), c(1, 2, 3, 3, 3, 3))
})

test_that("a stopped process can be stopped again", {
  ep <- product_process(lr)
  twice <- stopped(
    stopped(ep, stopping_time = after(4)),
    stopping_time = after(2)
  )
  update(ep, new_x = rep(1, 6))
  expect_equal(value(twice, Inf), 1.4^c(1, 2, 2, 2, 2, 2))
})

test_that("stopping at the threshold keeps a rejection in place", {
  # The stopped process stays above the threshold; the original falls back
  ep <- product_process(lr)
  frozen <- stopped(ep, stopping_time = above(20))
  update(ep, new_x = c(rep(1, 9), rep(0, 30)))

  expect_lt(value(ep), 20)
  expect_gte(value(frozen), 20)
  expect_identical(stopping_time(above(20), frozen), 9L)
})

test_that("stopped checks its arguments", {
  ep <- product_process(lr)
  expect_error(stopped(1, stopping_time = above(2)), "must be a process")
  expect_error(stopped(ep, stopping_time = 2), "stopping rule")
})

test_that("a stopped process prints its stopping time", {
  ep <- product_process(lr)
  frozen <- stopped(ep, stopping_time = after(2))
  expect_output(print(frozen), "Stopping time: not reached")
  update(ep, new_x = rep(1, 3))
  expect_output(print(frozen), "Stopping time: 2")
})

test_that("a stopped process knows its own stopping time", {
  ep <- product_process(function(x) rep(1.4, length(x)))
  frozen <- stopped(ep, stopping_time = above(2.5))  # 1.4^3 = 2.744
  expect_identical(stopping_time(frozen), NA_integer_)
  update(ep, new_x = rep(1, 2))
  expect_identical(stopping_time(frozen), NA_integer_)
  update(ep, new_x = rep(1, 5))
  expect_identical(stopping_time(frozen), 3L)
  expect_identical(stopping_time(frozen), stopping_time(above(2.5), ep))
})
