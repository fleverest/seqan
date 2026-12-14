three_bets <- function() {
  x <- observations()
  list(
    x = x,
    parts = list(
      product_process(combine(function(x) ifelse(x == 1, 1.4, 0.6), x)),
      product_process(combine(function(x) ifelse(x == 1, 0.6, 1.4), x)),
      product_process(combine(function(x) ifelse(x == 1, 1.1, 0.95), x))
    )
  )
}

random_portfolios <- function(n, k) {
  draws <- matrix(stats::rgamma(n * k, shape = 0.5), ncol = k)
  draws / rowSums(draws)
}

test_that("f_weighted() is the prior mean of constant rebalanced portfolios", {
  set.seed(11)
  portfolios <- random_portfolios(15, 3)
  prior <- stats::runif(15)
  flips <- stats::rbinom(200, 1, 0.65)

  bets <- three_bets()
  blend <- rebalanced(bets$parts, weights = f_weighted(portfolios, prior))
  constant <- lapply(seq_len(nrow(portfolios)), function(i) {
    rebalanced(bets$parts, weights = portfolios[i, ])
  })
  mixture <- mean_process(constant, weights = prior / sum(prior))
  update(bets$x, new_x = flips)

  expect_equal(value(blend, Inf), value(mixture, Inf), tolerance = 1e-10)
})

test_that("f_weighted() with one portfolio is that constant split", {
  bets <- three_bets()
  split <- c(0.2, 0.5, 0.3)
  blend <- rebalanced(bets$parts, weights = f_weighted(rbind(split)))
  constant <- rebalanced(bets$parts, weights = split)
  update(bets$x, new_x = c(1, 0, 0, 1, 1, 1, 0))
  expect_equal(value(blend, Inf), value(constant, Inf))
})

test_that("f_weighted() on the corners is the mean of the components", {
  bets <- three_bets()
  blend <- rebalanced(bets$parts, weights = f_weighted(diag(3)))
  update(bets$x, new_x = c(1, 0, 0, 1, 1, 1, 0))
  expect_equal(value(blend, Inf), value(mean_process(bets$parts), Inf))
})

test_that("f_weighted() does not depend on how the data arrive", {
  set.seed(12)
  portfolios <- random_portfolios(10, 3)
  flips <- stats::rbinom(120, 1, 0.6)

  at_once <- three_bets()
  whole <- rebalanced(at_once$parts, weights = f_weighted(portfolios))
  update(at_once$x, new_x = flips)

  in_parts <- three_bets()
  pieces <- rebalanced(in_parts$parts, weights = f_weighted(portfolios))
  for (chunk in split(flips, rep(1:7, times = c(1, 30, 2, 40, 17, 5, 25)))) {
    update(in_parts$x, new_x = chunk)
    value(pieces)
  }
  expect_equal(value(pieces, Inf), value(whole, Inf), tolerance = 1e-12)
})

test_that("f_weighted() gives the same one observation at a time", {
  set.seed(13)
  portfolios <- random_portfolios(10, 3)
  prior <- stats::runif(10)
  flips <- stats::rbinom(80, 1, 0.6)
  rule <- f_weighted(portfolios, prior)
  # The same rule without its way of working on many observations at once
  slow <- weight_rule(rule@start, rule@weights, rule@update)

  fast_bets <- three_bets()
  fast <- rebalanced(fast_bets$parts, weights = rule)
  update(fast_bets$x, new_x = flips)

  slow_bets <- three_bets()
  slowly <- rebalanced(slow_bets$parts, weights = slow)
  update(slow_bets$x, new_x = flips)

  expect_equal(value(slowly, Inf), value(fast, Inf), tolerance = 1e-12)
})

test_that("f_weighted() survives ruined portfolios and components", {
  x <- observations()
  parts <- list(
    product_process(combine(function(x) ifelse(x == 1, 2, 0), x)),
    product_process(combine(function(x) ifelse(x == 1, 0, 2), x))
  )
  share <- c(0, 0.5, 1)
  blend <- rebalanced(parts, weights = f_weighted(cbind(share, 1 - share)))
  constant <- lapply(share, function(s) {
    rebalanced(parts, weights = c(s, 1 - s))
  })
  update(x, new_x = c(1, 1, 0, 1))
  expect_equal(value(blend, Inf), value(mean_process(constant), Inf))
  expect_false(anyNA(value(blend, Inf)))
})

test_that("f_weighted() starts again after reset()", {
  bets <- three_bets()
  blend <- rebalanced(bets$parts, weights = f_weighted(diag(3)))
  update(blend, new_x = c(1, 1, 0))
  first <- value(blend, Inf)
  reset(blend)
  update(blend, new_x = c(1, 1, 0))
  expect_equal(value(blend, Inf), first)
})

test_that("f_weighted() checks its arguments", {
  expect_error(f_weighted(c(0.5, 0.5)), "numeric matrix")
  expect_error(f_weighted(rbind(c(0.5, 0.6))), "sum to 1")
  expect_error(f_weighted(rbind(c(1.5, -0.5))), "non-negative")
  expect_error(f_weighted(diag(2), prior = 1), "one non-negative number")
  expect_error(f_weighted(diag(2), prior = c(0, 0)), "at least one positive")

  bets <- three_bets()
  expect_error(
    rebalanced(bets$parts, weights = f_weighted(diag(2))),
    "2 columns, but there are 3"
  )
})

test_that("a weight rule sees an observation only after weighting it", {
  seen <- list()
  spy <- weight_rule(
    start = function(k) 0L,
    weights = function(state) {
      seen[[length(seen) + 1L]] <<- state
      c(1, 1, 1)
    },
    update = function(state, factors) state + 1L
  )
  bets <- three_bets()
  blend <- rebalanced(bets$parts, weights = spy)
  update(blend, new_x = c(1, 0, 1))
  value(blend)
  # The weights for observation t were asked for after t - 1 updates
  expect_identical(unlist(seen), 0:2)
})

test_that("a weight rule can reproduce exponential weights", {
  exponential <- function(eta) {
    weight_rule(
      start = function(k) numeric(k),
      weights = function(state) exp(eta * (state - max(state))),
      update = function(state, factors) state + log(factors)
    )
  }
  set.seed(14)
  flips <- stats::rbinom(100, 1, 0.6)

  by_rule <- three_bets()
  a <- rebalanced(by_rule$parts, weights = exponential(2))
  update(by_rule$x, new_x = flips)

  by_values <- three_bets()
  b <- rebalanced(by_values$parts, weights = function(m) m^2)
  update(by_values$x, new_x = flips)

  expect_equal(value(a, Inf), value(b, Inf))
})

test_that("weight rules are checked", {
  expect_error(weight_rule(1, identity, identity), "`start` must be a function")
  expect_error(
    weight_rule(function(k) 0, function(s) 1, function(s, f) s, label = 1),
    "single string"
  )
  bets <- three_bets()
  short <- weight_rule(function(k) 0, function(s) c(1, 1), function(s, f) s)
  blend <- rebalanced(bets$parts, weights = short)
  update(blend, new_x = 1)
  expect_error(value(blend), "one number for each process")
  expect_output(print(f_weighted(diag(2))), "F-weighted portfolio")
})
