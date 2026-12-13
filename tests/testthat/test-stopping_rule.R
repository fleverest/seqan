# Fair coin against p = 0.7: factors 1.4 (heads) and 0.6 (tails)
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5

# A process with the given path: the running product of its ratios. The path
# is only right up to rounding (the product is kept as a log), so thresholds in
# these tests sit clear of its values, not exactly on them.
with_path <- function(values) {
  p <- product_process(function(x) x)
  update(p, new_x = values / c(1, values[-length(values)]))
  p
}

test_that("above and below give the first crossing", {
  p <- with_path(c(2, 5, 3, 0.5, 8))

  expect_identical(stopping_time(above(4), p), 2L)
  expect_identical(stopping_time(below(1), p), 4L)
  expect_identical(stopping_time(above(100), p), NA_integer_)
  expect_identical(stopping_time(below(0.1), p), NA_integer_)
})

test_that("thresholds are inclusive", {
  n_seen <- counter()
  update(n_seen, new_x = 1:5)
  expect_identical(stopping_time(above(3), n_seen), 3L)
  expect_identical(stopping_time(below(1), n_seen), 1L)
})

test_that("log = TRUE compares the log of the value", {
  # Log values: log(2), 2 * log(2), 3 * log(2)
  doubling <- product_process(function(x) rep(2, length(x)))
  update(doubling, new_x = 1:3)

  expect_identical(stopping_time(above(2 * log(2), log = TRUE), doubling), 2L)
  expect_identical(stopping_time(above(1.5, log = TRUE), doubling), 3L)
  expect_identical(stopping_time(below(log(2), log = TRUE), doubling), 1L)
  # The threshold is not converted: 4 is a log value here
  expect_identical(stopping_time(above(4, log = TRUE), doubling), NA_integer_)
})

test_that("the scale is the one asked for, not the one stored", {
  # exp(800) overflows, so this product is infinite on the natural scale from
  # the first observation, but its log is finite
  huge <- product_process(log_scale_factor(function(x) rep(800, length(x))))
  update(huge, new_x = 1:3)

  expect_identical(stopping_time(above(1e300), huge), 1L)
  expect_identical(stopping_time(above(2000, log = TRUE), huge), 3L)
})

test_that("log = TRUE works for processes without a log scale", {
  n_seen <- counter()
  update(n_seen, new_x = 1:10)
  expect_identical(stopping_time(above(log(7), log = TRUE), n_seen), 7L)
})

test_that("rules do not fire before any data", {
  ep <- product_process(lr)
  expect_identical(stopping_time(above(1), ep), NA_integer_)
  expect_identical(stopping_time(below(1), ep), NA_integer_)
  expect_identical(stopping_time(after(1), ep), NA_integer_)
})

test_that("rules work on processes that are not products", {
  n_seen <- counter()
  update(n_seen, new_x = 1:10)

  expect_identical(stopping_time(above(7), n_seen), 7L)
  expect_identical(stopping_time(below(0), n_seen), NA_integer_)
})

test_that("a zero or negative threshold is compared on the natural scale", {
  p <- product_process(function(x) x)
  update(p, new_x = c(2, 0, 1))  # 2, 0, 0
  expect_identical(stopping_time(below(0), p), 2L)
  expect_identical(stopping_time(above(-1), p), 1L)
})

test_that("after fires at the nth observation", {
  ep <- product_process(lr)
  update(ep, new_x = rep(1, 4))
  expect_identical(stopping_time(after(5), ep), NA_integer_)

  update(ep, new_x = rep(1, 4))
  expect_identical(stopping_time(after(5), ep), 5L)
  expect_error(after(0), "positive whole number")
  expect_error(after(2.5), "positive whole number")
})

test_that("| takes the earlier stopping time and & the later", {
  p <- with_path(c(2, 5, 3, 0.5, 8))
  tau_early <- above(4)   # fires at 2
  tau_late <- below(1)    # fires at 4
  tau_never <- above(100)

  expect_identical(stopping_time(tau_early | tau_late, p), 2L)
  expect_identical(stopping_time(tau_late | tau_early, p), 2L)
  expect_identical(stopping_time(tau_early & tau_late, p), 4L)
  expect_identical(stopping_time(tau_early | tau_never, p), 2L)
  expect_identical(stopping_time(tau_never | tau_never, p), NA_integer_)
  expect_identical(stopping_time(tau_early & tau_never, p), NA_integer_)
  # The rules need not be firing at the same time: at observation 4 the value
  # is no longer above 4
  expect_identical(stopping_time((tau_early & tau_late) | after(3), p), 3L)
})

test_that("a custom rule sees only the path so far", {
  p <- with_path(c(2, 5, 3, 0.5, 8))
  seen <- list()
  second_fall <- stopping_rule(function(path) {
    seen[[length(seen) + 1L]] <<- path
    sum(diff(path) < 0) >= 2
  })

  expect_identical(stopping_time(second_fall, p), 4L)
  # Called once per observation until it fires, each time with a longer path
  expect_equal(seen, list(2, c(2, 5), c(2, 5, 3), c(2, 5, 3, 0.5)))
})

test_that("a custom rule that never fires gives NA", {
  p <- with_path(c(2, 5, 3))
  expect_identical(
    stopping_time(stopping_rule(function(path) FALSE), p),
    NA_integer_
  )
})

test_that("a custom rule must return a single TRUE or FALSE", {
  p <- with_path(c(2, 5, 3))
  expect_error(
    stopping_time(stopping_rule(function(path) c(TRUE, FALSE)), p),
    "single TRUE or FALSE"
  )
  expect_error(
    stopping_time(stopping_rule(function(path) NA), p),
    "single TRUE or FALSE"
  )
})

test_that("custom and built-in rules combine", {
  p <- with_path(c(2, 5, 3, 0.5, 8))
  fell <- stopping_rule(function(path) any(diff(path) < 0), label = "fell")

  expect_identical(stopping_time(fell, p), 3L)
  expect_identical(stopping_time(fell | above(4), p), 2L)
  expect_identical(stopping_time(fell & above(6), p), 5L)
})

test_that("rules check their arguments", {
  expect_error(above("a"), "single number")
  expect_error(below(c(1, 2)), "single number")
  expect_error(above(NA_real_), "single number")
  expect_error(above(1, log = NA), "TRUE or FALSE")
  expect_error(below(1, log = "yes"), "TRUE or FALSE")
  expect_error(stopping_rule(1), "function")
  expect_error(stopping_rule(function(path) TRUE, label = 1), "single string")
  expect_error(stopping_time(above(1), 1), "must be a process")
})

test_that("rules print their description", {
  expect_output(print(above(20)), "^Stopping rule: value >= 20")
  expect_output(print(below(-3, log = TRUE)), "log value <= -3")
  expect_output(print(below(0.5) | after(10)),
                "(value <= 0.5) or (observations >= 10)", fixed = TRUE)
  expect_output(print(above(2) & after(3)),
                "(value >= 2) and (observations >= 3)", fixed = TRUE)
  expect_output(print(stopping_rule(function(path) TRUE)), "custom rule")
})
