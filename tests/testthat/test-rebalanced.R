heads_tails <- function() {
  flips <- observations()
  list(
    flips = flips,
    heads = product_process(combine(\(x) ifelse(x == 1, 1.4, 0.6), flips)),
    tails = product_process(combine(\(x) ifelse(x == 1, 0.6, 1.4), flips))
  )
}

# The definition, written as a loop
rebalance_by_hand <- function(factors, g) {
  values <- rep(1, ncol(factors))
  blend <- 1
  path <- numeric(nrow(factors))
  for (t in seq_len(nrow(factors))) {
    w <- g(values / max(values))
    blend <- blend * sum(w / sum(w) * factors[t, ])
    values <- values * factors[t, ]
    path[t] <- blend
  }
  path
}

test_that("rebalanced() follows its definition", {
  set.seed(21)
  x <- rbinom(80, 1, 0.65)
  factors <- cbind(ifelse(x == 1, 1.4, 0.6), ifelse(x == 1, 0.6, 1.4))
  for (g in list(\(m) m, \(m) m^2, \(m) sqrt(m), \(m) m + 0.1)) {
    built <- heads_tails()
    blend <- rebalanced(built$heads, built$tails, weights = g)
    expect_identical(value(blend), 1)
    update(blend, new_x = x)
    expect_equal(value(blend, Inf), rebalance_by_hand(factors, g))
  }
})

test_that("all the wealth can follow the leader", {
  # Factors chosen so that the two components are never level after the start
  x <- observations()
  first <- product_process(combine(\(x) ifelse(x == 1, 1.5, 0.7), x))
  second <- product_process(combine(\(x) ifelse(x == 1, 0.8, 1.1), x))
  blend <- rebalanced(first, second, weights = \(m) m == 1)
  set.seed(26)
  data <- rbinom(40, 1, 0.5)
  update(x, new_x = data)

  f <- cbind(ifelse(data == 1, 1.5, 0.7), ifelse(data == 1, 0.8, 1.1))
  values <- rbind(1, apply(f, 2, cumprod))[1:40, ]
  leader <- ifelse(values[, 1] > values[, 2], 1, 2)
  expected <- ifelse(leader == 1, f[, 1], f[, 2])
  expected[1] <- mean(f[1, ])   # level at the start: shared equally
  expect_equal(value(blend, Inf), cumprod(expected))
})

test_that("weights in proportion to past values give the equally weighted mean", {
  built <- heads_tails()
  third <- product_process(combine(\(x) 1 + 0.2 * (x - 0.5), built$flips))
  parts <- list(built$heads, built$tails, third)
  blend <- rebalanced(parts, weights = \(m) m)
  set.seed(22)
  update(built$flips, new_x = rbinom(70, 1, 0.6))
  expect_equal(value(blend, Inf), value(mean_process(parts), Inf))
  expect_equal(
    value(blend, Inf, log = TRUE), value(mean_process(parts), Inf, log = TRUE)
  )
})

test_that("fixed weights rebalance to the same split every time", {
  built <- heads_tails()
  even <- rebalanced(built$heads, built$tails, weights = c(1, 1))
  tilted <- rebalanced(built$heads, built$tails, weights = c(3, 1))
  x <- c(1, 1, 0, 1, 0, 0, 1)
  update(built$flips, new_x = x)
  # Half gains 40% and half loses 40%, whatever happens
  expect_equal(value(even, Inf), rep(1, 7))
  expect_equal(
    value(tilted, Inf),
    cumprod(0.75 * ifelse(x == 1, 1.4, 0.6) + 0.25 * ifelse(x == 1, 0.6, 1.4))
  )
})

test_that("weights can be predictable processes, and only those", {
  built <- heads_tails()
  by_rule <- rebalanced(built$heads, built$tails, weights = \(m) m^2)
  by_process <- rebalanced(
    built$heads, built$tails,
    weights = list(lag(built$heads)^2, lag(built$tails)^2)
  )
  set.seed(23)
  update(built$flips, new_x = rbinom(50, 1, 0.7))
  expect_equal(value(by_process, Inf), value(by_rule, Inf))

  expect_error(
    rebalanced(built$heads, built$tails,
               weights = list(built$heads, built$tails)),
    "must be predictable"
  )
  expect_error(
    rebalanced(built$heads, built$tails, weights = list(lag(built$heads))),
    "one process for each"
  )
})

test_that("rebalanced() gives the same path however the data arrive", {
  set.seed(24)
  x <- rbinom(60, 1, 0.7)
  whole <- heads_tails()
  at_once <- rebalanced(whole$heads, whole$tails, weights = \(m) m^2)
  update(at_once, new_x = x)

  calls <- 0L
  rule <- function(m) {
    calls <<- calls + nrow(m)
    m^2
  }
  built <- heads_tails()
  one_by_one <- rebalanced(built$heads, built$tails, weights = rule)
  for (flip in x) {
    update(one_by_one, new_x = flip)
    value(one_by_one)
  }
  expect_equal(value(one_by_one, Inf), value(at_once, Inf))
  # Each observation is weighed once
  expect_identical(calls, 60L)

  reset(one_by_one)
  expect_identical(value(one_by_one), 1)
  update(one_by_one, new_x = x[1:10])
  expect_equal(value(one_by_one, Inf), value(at_once, Inf)[1:10])
})

test_that("very large and infinite components do not break the weights", {
  x <- observations()
  huge <- product_process(combine(\(x) exp(400), x))
  small <- product_process(combine(\(x) 0.5, x))
  blend <- rebalanced(huge, small, weights = \(m) m^2)
  update(x, new_x = 1:4)
  # The values overflow, but the weights are still proportions
  expect_true(all(is.finite(value(blend, Inf, log = TRUE))))
  expect_equal(
    diff(value(blend, Inf, log = TRUE))[3], 400, tolerance = 1e-8
  )

  y <- observations()
  certain <- product_process(combine(\(y) if (y > 2) Inf else 2, y))
  other <- product_process(combine(\(y) 0.5, y))
  both <- rebalanced(certain, other, weights = \(m) m)
  update(y, new_x = 1:5)
  expect_equal(value(both, Inf), c(1.25, 2.125, Inf, Inf, Inf))
})

test_that("rebalanced() works on batched products and inside a test", {
  x <- observations()
  in_fives <- product_process(batched(x, \(v) exp(mean(v) - 0.5), size = 5))
  each <- product_process(combine(\(v) exp(0.2 * (v - 0.5)), x))
  blend <- rebalanced(in_fives, each, weights = \(m) m)
  test <- sequential_test(blend, reject = above(3))
  set.seed(25)
  update(test, new_x = runif(40, 0.3, 1))
  expect_equal(
    value(blend, Inf), value(mean_process(in_fives, each), Inf)
  )
  expect_false(predictable(blend))
})

test_that("rebalanced() checks its arguments", {
  built <- heads_tails()
  expect_error(rebalanced(built$heads, weights = \(m) m), "at least two")
  expect_error(
    rebalanced(built$heads, running_sum(built$flips), weights = \(m) m),
    "must be a product_process"
  )
  expect_error(
    rebalanced(built$heads, built$tails, weights = c(1, 2, 3)),
    "one number for each"
  )
  expect_error(
    rebalanced(built$heads, built$tails, weights = "even"), "must be a function"
  )

  bad <- function(rule, message) {
    made <- heads_tails()
    blend <- rebalanced(made$heads, made$tails, weights = rule)
    update(made$flips, new_x = c(1, 0, 1))
    expect_error(value(blend), message)
  }
  bad(\(m) -m, "non-negative")
  bad(\(m) m * 0, "At least one weight")
  bad(\(m) 1, "one value for each process")
  bad(\(m) m * NA, "finite")
})
