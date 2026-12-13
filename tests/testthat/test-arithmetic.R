test_that("arithmetic on processes works observation by observation", {
  x <- observations()
  total <- running_sum(x)
  seen <- counter(x)
  data <- c(1, 0, 1, 1, 0)
  update(x, new_x = data)

  sums <- cumsum(data)
  expect_equal(value(total + seen, Inf), sums + 1:5)
  expect_equal(value(total - seen, Inf), sums - 1:5)
  expect_equal(value(total * seen, Inf), sums * 1:5)
  expect_equal(value(total / seen, Inf), sums / 1:5)
  expect_equal(value(seen^total, Inf), (1:5)^sums)
  expect_equal(value(-total, Inf), -sums)
})

test_that("a single number can be on either side", {
  x <- observations()
  total <- running_sum(x)
  update(x, new_x = c(2, 3, 5))
  sums <- c(2, 5, 10)
  expect_equal(value(total + 1, Inf), sums + 1)
  expect_equal(value(1 - total, Inf), 1 - sums)
  expect_equal(value(2 * total, Inf), 2 * sums)
  expect_equal(value(20 / total, Inf), 20 / sums)
  expect_equal(value(total^2, Inf), sums^2)
  expect_equal(value(2^total, Inf), 2^sums)
  expect_equal(value((1 + total) / (2 + counter(x)), Inf), (1 + sums) / (2 + 1:3))
})

test_that("arithmetic starts from the starting values, and extends", {
  x <- observations()
  guess <- (1 + running_sum(x)) / (2 + counter(x))
  expect_equal(value(guess), 0.5)
  for (flip in c(1, 1, 0)) update(x, new_x = flip)
  expect_equal(value(guess, Inf), c(2 / 3, 3 / 4, 3 / 5))
  reset(x)
  expect_equal(value(guess), 0.5)
})

test_that("arithmetic matches combine(), and keeps predictability", {
  x <- observations()
  a <- lag(running_sum(x))
  b <- lag(counter(x))
  by_hand <- combine(\(a, b) (1 + a) / (2 + b), a, b, vectorised = TRUE)
  update(x, new_x = c(1, 0, 0, 1))
  expect_equal(value((1 + a) / (2 + b), Inf), value(by_hand, Inf))
  expect_true(predictable((1 + a) / (2 + b)))
  expect_false(predictable(a * x))
  expect_output(print(a * 2), "lagged\\) \\* 2")
})

test_that("arithmetic refuses what it cannot do", {
  x <- observations()
  expect_error(x + c(1, 2), "single number")
  expect_error(c(1, 2) * x, "single number")
  expect_error(x + "a")
  # Stopping rules keep their own operators
  expect_true(S7::S7_inherits(above(2) | after(3), stopping_rule))
})

test_that("lag() can be given the value to start from", {
  x <- observations()
  average <- running_mean(x)
  update(x, new_x = c(1, 0, 1))
  expect_equal(value(lag(average), Inf), c(NaN, 1, 0.5))
  expect_equal(value(lag(average, default = 0.5), Inf), c(0.5, 1, 0.5))
  expect_equal(value(lag(average, k = 2, default = 0.5), Inf), c(0.5, 0.5, 1))
  expect_equal(value(lag(x, default = 0), Inf), c(0, 1, 0))

  fresh <- lag(running_mean(observations()), default = 0.5)
  expect_equal(value(fresh), 0.5)
  expect_true(predictable(fresh))
  expect_error(lag(x, default = c(1, 2)), "single value")
})

test_that("lag(default = ) gives the same path however the data arrive", {
  build <- \() {
    x <- observations()
    list(x = x, l = lag(running_mean(x), k = 2, default = 0.25))
  }
  data <- c(1, 0, 0, 1, 1, 0, 1)
  whole <- build()
  update(whole$x, new_x = data)
  one_by_one <- build()
  for (value in data) {
    update(one_by_one$x, new_x = value)
    value(one_by_one$l)
  }
  expect_equal(value(one_by_one$l, Inf), value(whole$l, Inf))
})

test_that("lagged() is lag() under another name", {
  x <- observations()
  total <- running_sum(x)
  update(x, new_x = c(3, 1, 4))
  expect_equal(value(lagged(total), Inf), value(lag(total), Inf))
  expect_equal(value(lagged(total, k = 2), Inf), value(lag(total, k = 2), Inf))
  expect_equal(value(lagged(x, default = 0), Inf), c(0, 3, 1))
  expect_true(predictable(lagged(total)))
  expect_error(lagged(1), "must be a process")
})

test_that("an infinite population gives sampling with replacement", {
  x <- observations()
  left <- remaining_mean(x, pop_size = Inf, pop_mean = 0.4)
  direct <- remaining_mean(pop_size = Inf, pop_mean = 0.4)
  expect_equal(value(left), 0.4)
  expect_equal(value(direct), 0.4)
  update(x, new_x = c(1, 0, 1, 1))
  update(direct, new_x = c(1, 0, 1, 1))
  expect_equal(value(left, Inf), rep(0.4, 4))
  expect_equal(value(direct, Inf), rep(0.4, 4))
  expect_error(remaining_mean(pop_size = 2.5, pop_mean = 0.5), "whole number")
  expect_error(remaining_mean(pop_size = -Inf, pop_mean = 0.5), "whole number")
})
