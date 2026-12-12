# Fair coin against p = 0.7: factors 1.4 (heads) and 0.6 (tails)
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5

test_that("a test rejects when its rule first fires", {
  # 1.4^9 = 20.7 is the first power of 1.4 above 20
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = above(20))

  update(test, new_x = rep(1, 8))
  expect_equal(decision(test), "continue")
  expect_false(is_stopped(test))
  expect_identical(stopping_time(test), NA_integer_)

  update(test, new_x = c(1, 1))
  expect_equal(decision(test), "reject_H0")
  expect_true(is_stopped(test))
  expect_identical(stopping_time(test), 9L)
})

test_that("a test keeps its decision while the process moves on", {
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = above(20))
  update(test, new_x = rep(1, 9))
  update(test, new_x = rep(0, 30))

  expect_equal(decision(test), "reject_H0")
  expect_identical(stopping_time(test), 9L)
  expect_equal(n_obs(test), 39)
  expect_equal(value(test), 1.4^9 * 0.6^30)
})

test_that("a test with only a reject rule never accepts", {
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = above(20))
  update(test, new_x = rep(0, 500))
  expect_equal(decision(test), "continue")
})

test_that("a test can accept, and the first rule to fire decides", {
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = above(1.4^2), accept = below(0.6^2))

  update(test, new_x = c(1, 0, 0, 0))  # 1.4, 0.84, 0.504, 0.302
  expect_equal(decision(test), "accept_H0")
  expect_identical(stopping_time(test), 4L)

  # Crossing the other boundary later changes nothing
  update(test, new_x = rep(1, 10))
  expect_equal(decision(test), "accept_H0")
  expect_identical(stopping_time(test), 4L)
})

test_that("a test with only an accept rule works", {
  ep <- product_process(lr)
  test <- sequential_test(ep, accept = below(0.5))
  update(test, new_x = c(0, 0))
  expect_equal(decision(test), "accept_H0")
  expect_identical(stopping_time(test), 2L)
})

test_that("a tie between the rules goes to rejection", {
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = after(3), accept = after(3))
  update(test, new_x = rep(1, 5))
  expect_equal(decision(test), "reject_H0")
  expect_identical(stopping_time(test), 3L)
})

test_that("a test is a view: it sees updates made to the process", {
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = above(20))

  update(ep, new_x = rep(1, 9))
  expect_equal(decision(test), "reject_H0")
  expect_equal(value(test), value(ep))
  expect_equal(value(test, Inf), value(ep, Inf))
  expect_equal(value(test, log = TRUE), value(ep, log = TRUE))
  expect_equal(n_obs(test), n_obs(ep))
})

test_that("several tests can watch one process", {
  ep <- product_process(lr)
  lenient <- sequential_test(ep, reject = above(1 / 0.05))
  strict <- sequential_test(ep, reject = above(1 / 0.001))

  update(lenient, new_x = rep(1, 12))  # 1.4^12 = 56.7
  expect_equal(decision(lenient), "reject_H0")
  expect_equal(decision(strict), "continue")
  expect_equal(n_obs(strict), 12)

  update(strict, new_x = rep(1, 9))  # 1.4^21 = 1171
  expect_identical(stopping_time(lenient), 9L)
  expect_identical(stopping_time(strict), 21L)
})

test_that("resetting a test resets its process", {
  ep <- product_process(lr)
  test <- sequential_test(ep, reject = above(20))
  update(test, new_x = rep(1, 9))

  reset(test)
  expect_equal(decision(test), "continue")
  expect_equal(n_obs(ep), 0)
  expect_identical(value(ep), 1)
})

test_that("a test can be fed from the stream of its process", {
  x <- rep(1, 9)
  test <- sequential_test(
    product_process(lr, stream = stream(vector_source(x))),
    reject = above(20)
  )
  update(test)
  expect_identical(stopping_time(test), 9L)
})

test_that("a test works on a process that is not a product", {
  n_seen <- counter()
  test <- sequential_test(n_seen, reject = above(5))
  update(test, new_x = letters[1:8])
  expect_equal(decision(test), "reject_H0")
  expect_identical(stopping_time(test), 5L)
})

test_that("a test of a stopped process cannot decide after the stopping time", {
  ep <- product_process(lr)
  test <- sequential_test(
    stopped(ep, stopping_time = after(5)),
    reject = above(20)
  )
  update(test, new_x = rep(1, 30))
  expect_equal(decision(test), "continue")
  expect_equal(decision(sequential_test(ep, reject = above(20))), "reject_H0")
})

test_that("update returns the test invisibly", {
  test <- sequential_test(product_process(lr), reject = above(20))
  expect_invisible(update(test, new_x = 1))
  expect_identical(update(test, new_x = 1), test)
})

test_that("sequential_test checks its arguments", {
  ep <- product_process(lr)
  expect_error(sequential_test(ep), "at least one")
  expect_error(sequential_test(ep, reject = 20), "stopping rule")
  expect_error(sequential_test(ep, accept = "never"), "stopping rule")
  expect_error(sequential_test(lr, reject = above(20)), "must be a process")
})

test_that("a test prints its rules and decision", {
  test <- sequential_test(
    product_process(lr), reject = above(20), accept = below(0.05)
  )
  update(test, new_x = rep(1, 9))
  expect_output(print(test), "Reject H0 when: value >= 20")
  expect_output(print(test), "Accept H0 when: value <= 0.05")
  expect_output(print(test), "Stopping time: 9")
  expect_output(print(test), "Decision: reject_H0")
})
