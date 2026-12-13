# Fair coin against p = 0.7: e-values 1.4 (heads) and 0.6 (tails)
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5

test_that("product_process is the running product of e-values", {
  x <- c(1, 1, 0, 1)
  ep <- product_process(lr)
  update(ep, new_x = x)

  expect_equal(value(ep), prod(lr(x)))
  expect_equal(value(ep, Inf), cumprod(lr(x)))
  expect_equal(value(ep, Inf, log = TRUE), cumsum(log(lr(x))))
  expect_equal(n_obs(ep), 4)
  expect_equal(decision(level(ep)), "continue")
  expect_identical(stopping_time(level(ep)), NA_integer_)
})

test_that("product_process gives the same path however the data are batched", {
  x <- c(1, 0, 1, 1, 0, 1, 1, 1)
  whole <- product_process(lr)
  update(whole, new_x = x)

  pieces <- product_process(lr)
  update(pieces, new_x = x[1:3])
  update(pieces, new_x = x[4])
  update(pieces, new_x = x[5:8])

  expect_equal(value(pieces, Inf), value(whole, Inf))
})

test_that("product_process rejects when it first reaches 1 / alpha", {
  # 1.4^9 = 20.7 is the first power of 1.4 above 20
  ep <- product_process(lr)
  update(ep, new_x = rep(1, 8))
  expect_equal(decision(level(ep)), "continue")

  update(ep, new_x = c(1, 1))
  expect_equal(decision(level(ep)), "reject_H0")
  expect_true(is_stopped(level(ep)))
  expect_equal(stopping_time(level(ep)), 9)
})

test_that("product_process freezes its decision but keeps accumulating", {
  ep <- product_process(lr)
  update(ep, new_x = rep(1, 9))
  update(ep, new_x = rep(0, 30))

  expect_equal(decision(level(ep)), "reject_H0")
  expect_equal(stopping_time(level(ep)), 9)
  expect_equal(n_obs(ep), 39)
  expect_equal(value(ep), 1.4^9 * 0.6^30)
})

test_that("product_process never accepts the null", {
  ep <- product_process(lr)
  update(ep, new_x = rep(0, 500))
  expect_equal(decision(level(ep)), "continue")

  # Not even when the e-process hits zero
  zero <- product_process(function(x) rep(0, length(x)))
  update(zero, new_x = 1:3)
  expect_equal(value(zero), 0)
  expect_equal(decision(level(zero)), "continue")
})

test_that("an infinite e-value rejects and is absorbing", {
  e <- function(x) c(2, Inf, 0, 3)[x]
  ep <- product_process(e)
  update(ep, new_x = 1:4)

  expect_equal(value(ep, Inf), c(2, Inf, Inf, Inf))
  expect_equal(decision(level(ep)), "reject_H0")
  expect_equal(stopping_time(level(ep)), 2)

  update(ep, new_x = 3)
  expect_equal(value(ep), Inf)
})

test_that("a zero e-value is absorbing too", {
  e <- function(x) c(2, 0, Inf)[x]
  ep <- product_process(e)
  update(ep, new_x = 1:3)

  expect_equal(value(ep, Inf), c(2, 0, 0))
  expect_equal(decision(level(ep)), "continue")
})

test_that("product_process uses an e-variable's log form when it offers one", {
  with_log_form <- S7::new_class(
    "with_log_form",
    parent = S7::class_function,
    properties = list(log_f = S7::class_any)
  )
  # The function itself would fail: only the log form can be used
  e <- with_log_form(
    function(x) stop("should not be called"),
    log_f = function(x) log(lr(x))
  )
  ep <- product_process(e)
  update(ep, new_x = c(1, 0))
  expect_equal(value(ep), 1.4 * 0.6)

  # A NULL log form falls back to the function
  ep <- product_process(with_log_form(lr, log_f = NULL))
  update(ep, new_x = c(1, 0))
  expect_equal(value(ep), 1.4 * 0.6)
})

test_that("product_process treats matrix rows as records", {
  # E-value of a row: twice the share of its first column
  e <- function(x) 2 * x[, 1] / rowSums(x)
  batches <- rbind(c(3, 1), c(1, 1), c(1, 3))
  ep <- product_process(e)
  update(ep, new_x = batches)

  expect_equal(n_obs(ep), 3)
  expect_equal(value(ep, Inf), cumprod(c(1.5, 1, 0.5)))
})

test_that("conditional sees exactly the records before each one", {
  seen <- list()
  spy <- function(ep) {
    seen[[length(seen) + 1L]] <<- outcomes(ep)
    function(x) 1
  }
  ep <- product_process(batched(observations(), conditional = spy))
  update(ep, new_x = c(5, 6))
  update(ep, new_x = 7)

  expect_equal(seen, list(numeric(0), 5, c(5, 6)))
  expect_equal(value(ep, Inf), c(1, 1, 1))
})

test_that("conditional gets past matrix records as rows", {
  seen <- list()
  spy <- function(ep) {
    seen[[length(seen) + 1L]] <<- outcomes(ep)
    function(x) 1
  }
  batches <- rbind(c(3, 1), c(1, 1), c(1, 3))
  ep <- product_process(batched(observations(), conditional = spy))
  update(ep, new_x = batches[1:2, ])
  update(ep, new_x = batches[3, , drop = FALSE])

  expect_equal(dim(seen[[1]]), c(0L, 2L))
  expect_equal(seen[[2]], batches[1, , drop = FALSE])
  expect_equal(seen[[3]], batches[1:2, ])
})

test_that("a plug-in conditional matches the product computed by hand", {
  plug_in <- function(ep) {
    past <- outcomes(ep)
    p_hat <- (sum(past) + 1) / (length(past) + 2)
    function(x) ifelse(x == 1, p_hat, 1 - p_hat) / 0.5
  }
  x <- c(1, 1, 0, 1)
  p_hat <- c(1 / 2, 2 / 3, 3 / 4, 3 / 5)
  by_hand <- cumprod(ifelse(x == 1, p_hat, 1 - p_hat) / 0.5)

  ep <- product_process(batched(observations(), conditional = plug_in))
  update(ep, new_x = x)
  expect_equal(value(ep, Inf), by_hand)
})

test_that("a conditional null handles sampling without replacement", {
  urn <- function(ep, n_balls = 4, red_null = 2, red_alt = 3) {
    past <- outcomes(ep)
    left <- n_balls - length(past)
    p_null <- (red_null - sum(past)) / left
    p_alt <- (red_alt - sum(past)) / left
    function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
  }
  ep <- product_process(batched(observations(), conditional = urn))

  # Two reds: (3/4)/(2/4) then (2/3)/(1/3)
  update(ep, new_x = c(1, 1))
  expect_equal(value(ep, Inf), c(1.5, 3))
  expect_equal(decision(level(ep)), "continue")

  # A third red is impossible under the null
  update(ep, new_x = 1)
  expect_equal(value(ep), Inf)
  expect_equal(decision(level(ep)), "reject_H0")
  expect_equal(stopping_time(level(ep)), 3)
})

test_that("reset clears a product_process, including the past it has seen", {
  seen <- list()
  spy <- function(ep) {
    seen[[length(seen) + 1L]] <<- outcomes(ep)
    function(x) 30
  }
  ep <- product_process(batched(observations(), conditional = spy))
  update(ep, new_x = c(5, 6))
  expect_equal(decision(level(ep)), "reject_H0")

  reset(ep)
  expect_equal(decision(level(ep)), "continue")
  expect_identical(stopping_time(level(ep)), NA_integer_)
  expect_equal(n_obs(ep), 0)
  expect_identical(value(ep), 1)
  expect_identical(value(ep, Inf), numeric(0))

  update(ep, new_x = 7)
  expect_equal(seen[[3]], numeric(0))
})

test_that("product_process can be fed from a stream", {
  x <- rep(1, 5)
  ep <- product_process(lr, stream = stream(vector_source(x)))
  update(ep)
  expect_equal(n_obs(ep), 5)

  x <- c(x, rep(1, 4))
  update(ep)
  expect_equal(stopping_time(level(ep)), 9)
})

test_that("product_process checks its arguments", {
  expect_error(product_process(1), "a process, a function or a batch")
  expect_error(
    product_process(
      combine(lr, observations()), stream = stream(vector_source(1:3))
    ),
    "cannot have a stream"
  )
})

test_that("product_process rejects malformed e-values", {
  expect_error(
    update(product_process(function(x) 1), new_x = 1:3),
    "one factor per record"
  )
  expect_error(
    update(product_process(function(x) rep(-1, length(x))), new_x = 1:3),
    "non-negative"
  )
  expect_error(
    update(product_process(function(x) rep(NA_real_, length(x))), new_x = 1:3),
    "missing"
  )
  expect_error(
    update(
      product_process(batched(observations(), conditional = function(b) 2)),
      new_x = 1:3
    ),
    "function or a batch"
  )
})

test_that("a failed update leaves the product_process unchanged", {
  e <- function(x) if (any(x < 0)) stop("bad data") else rep(2, length(x))
  ep <- product_process(batched(observations(), conditional = function(b) e))
  update(ep, new_x = c(1, 2))
  expect_error(update(ep, new_x = c(3, -1)), "bad data")

  expect_equal(n_obs(ep), 2)
  expect_equal(value(ep, Inf), c(2, 4))
  update(ep, new_x = 3)
  expect_equal(value(ep, Inf), c(2, 4, 8))
})

test_that("a product_process starts at 1", {
  ep <- product_process(lr)
  expect_identical(value(ep), 1)
  expect_identical(value(ep, log = TRUE), 0)
  expect_identical(value(ep, Inf), numeric(0))
  expect_identical(value(ep, 3), numeric(0))

  # The current value and the end of the path agree once there are data
  update(ep, new_x = c(1, 0))
  expect_equal(value(ep), utils::tail(value(ep, Inf), 1))
})

test_that("history and batch log are right however the data arrive", {
  plug_in <- function(ep) {
    past <- outcomes(ep)
    p_hat <- (sum(past) + 1) / (length(past) + 2)
    function(x) ifelse(x == 1, 2 * p_hat, 2 * (1 - p_hat))
  }
  set.seed(1)
  x <- rbinom(50, 1, 0.7)

  at_once <- product_process(batched(observations(), conditional = plug_in))
  update(at_once, new_x = x)

  one_by_one <- product_process(batched(observations(), conditional = plug_in))
  for (flip in x) update(one_by_one, new_x = flip)

  expect_length(value(at_once, Inf), 50)
  expect_equal(value(one_by_one, Inf), value(at_once, Inf))
  expect_equal(batches(one_by_one), batches(at_once))
  expect_equal(nrow(batches(at_once)), 50)
  expect_equal(batches(at_once)$n, 1:50)
  expect_equal(last_batch(at_once)$n, 50)
  expect_equal(last_batch(at_once)$value, value(at_once))

  reset(at_once)
  expect_identical(value(at_once, Inf), numeric(0))
  expect_equal(nrow(batches(at_once)), 0)
  expect_null(last_batch(at_once))
})

test_that("a failed update leaves the history and batch log as they were", {
  fails_on_two <- function(ep) {
    function(x) if (any(x == 2)) stop("no twos") else rep(1.5, length(x))
  }
  ep <- product_process(batched(observations(), conditional = fails_on_two))
  update(ep, new_x = c(1, 1, 1))
  before <- list(value(ep, Inf), batches(ep), n_obs(ep))

  expect_error(update(ep, new_x = c(1, 1, 2, 1)), "no twos")
  expect_equal(list(value(ep, Inf), batches(ep), n_obs(ep)), before)

  update(ep, new_x = c(1, 1))
  expect_equal(value(ep, Inf), 1.5^(1:5))
})

# Applying a factor to another process -----------------------------------------

lr_x <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
heads_in <- function(size) {
  function(x) dbinom(sum(x), size, 0.7) / dbinom(sum(x), size, 0.5)
}
# Batch size from the evidence so far, alternative from the outcomes so far
adaptive <- function(ep) {
  past <- outcomes(ep)
  p_hat <- (sum(past) + 1) / (length(past) + 2)
  size <- if (evidence(ep, log = TRUE) > 1) 3L else 7L
  batch(
    function(x) dbinom(sum(x), size, p_hat) / dbinom(sum(x), size, 0.5),
    size = size, data = list(p_hat = p_hat)
  )
}

test_that("a plain factor applied to a process matches the same on raw data", {
  set.seed(11)
  flips <- rbinom(60, 1, 0.7)
  obs <- observations()
  ep <- product_process(batched(obs, lr_x))
  direct <- product_process(lr_x)
  expect_identical(value(ep), 1)
  expect_identical(value(ep, Inf), numeric(0))
  for (chunk in split(flips, rep(1:6, each = 10))) {
    update(ep, new_x = chunk)
    update(direct, new_x = chunk)
    expect_equal(value(ep), value(direct))
  }
  expect_equal(value(ep, Inf), value(direct, Inf))
  expect_equal(value(ep, Inf, log = TRUE), value(direct, Inf, log = TRUE))
  expect_identical(n_obs(ep), 60L)
  expect_equal(
    value(ep, Inf),
    value(product_process(combine(lr_x, obs, vectorised = TRUE)), Inf)
  )
})

test_that("batched and conditional products can read from a process", {
  set.seed(12)
  votes <- sample(1:3, 100, replace = TRUE, prob = c(5, 3, 2))
  recode <- function(v) as.numeric(v == 1)
  chunks <- split(votes, rep(1:10, c(1, 2, 30, 4, 13, 9, 1, 20, 15, 5)))

  for (make in list(
    function(x) batched(x, heads_in(10), size = 10),
    function(x) batched(x, conditional = adaptive)
  )) {
    obs <- observations()
    ep <- product_process(make(combine(recode, obs)))
    direct <- product_process(make(observations()))
    for (chunk in chunks) {
      update(ep, new_x = chunk)
      update(direct, new_x = recode(chunk))
      expect_equal(value(ep), value(direct))
      expect_identical(n_pending(ep), n_pending(direct))
    }
    expect_equal(value(ep, Inf), value(direct, Inf))
    expect_equal(batches(ep), batches(direct))
    expect_equal(outcomes(ep), outcomes(direct))
    expect_identical(next_batch(ep)$size, next_batch(direct)$size)
  }
})

test_that("products of batched processes share one set of observations", {
  set.seed(13)
  votes <- sample(1:3, 80, replace = TRUE)
  obs <- observations()
  eps <- lapply(1:2, function(j) {
    scores <- combine(function(v) as.numeric(v == j), obs)
    stopped(
      product_process(batched(scores, heads_in(5), size = 5)),
      stopping_time = above(3)
    )
  })
  both <- min_process(eps)
  test <- sequential_test(both, reject = above(3))
  update(test, new_x = votes[1:33])
  update(test, new_x = votes[34:80])
  expect_identical(n_obs(obs), 80L)

  expected <- lapply(1:2, function(j) {
    ep <- product_process(batch(heads_in(5), size = 5))
    update(ep, new_x = as.numeric(votes == j))
    value(stopped(ep, stopping_time = above(3)), Inf)
  })
  expect_equal(value(both, Inf), pmin(expected[[1]], expected[[2]]))
})

test_that("a batched process starts again after a reset", {
  obs <- observations()
  ep <- product_process(batched(obs, conditional = adaptive))
  set.seed(14)
  first <- rbinom(20, 1, 0.7)
  second <- rbinom(30, 1, 0.7)
  update(ep, new_x = first)
  reset(ep)
  expect_identical(n_obs(obs), 0L)
  expect_identical(value(ep), 1)
  expect_identical(nrow(batches(ep)), 0L)
  update(obs, new_x = second)

  direct <- product_process(batched(observations(), conditional = adaptive))
  update(direct, new_x = second)
  expect_equal(value(ep, Inf), value(direct, Inf))
  expect_equal(batches(ep), batches(direct))
})

test_that("a factor that fails is reported when the data arrive", {
  obs <- observations()
  fussy <- function(x) if (any(x > 1)) stop("too big") else rep(2, length(x))
  ep <- product_process(batched(obs, function(x) prod(fussy(x)), size = 2))
  update(ep, new_x = c(1, 1, 1))
  expect_equal(value(ep), 4)

  # Through the product: refused, and the data are taken back out
  expect_error(update(ep, new_x = c(1, 5, 1)), "too big")
  expect_identical(n_obs(obs), 3L)
  expect_equal(value(ep, Inf), c(1, 4, 4))
  update(ep, new_x = c(1, 1))
  expect_equal(value(ep, Inf), c(1, 4, 4, 16, 16))

  # Straight into the observations: found when the product is next read
  update(obs, new_x = c(5, 1))
  expect_error(value(ep), "too big")
  expect_error(value(ep, Inf), "too big")
})

test_that("batched checks its arguments", {
  obs <- observations()
  expect_error(batched(1, lr_x), "must be a process")
  expect_error(batched(obs), "exactly one")
  expect_error(batched(obs, lr_x, conditional = adaptive), "exactly one")
  expect_error(batched(obs, 1), "function or a batch")
  expect_error(batched(obs, conditional = 1), "must be a function")
  expect_error(batched(obs, batch(lr_x, size = 2), size = 3), "already has")
  expect_error(batched(obs, conditional = adaptive, size = 3), "chooses its own")
  expect_error(batched(obs, lr_x, size = 0), "positive whole number")
})

test_that("a batched process is 1 except where a batch completes", {
  b <- batched(observations(), function(x) 2, size = 3)
  expect_identical(value(b), 1)
  expect_identical(evidence(b), 1)
  update(b, new_x = 1:8)
  expect_equal(value(b, Inf), c(1, 1, 2, 1, 1, 2, 1, 1))
  expect_equal(value(b, Inf, log = TRUE), log(c(1, 1, 2, 1, 1, 2, 1, 1)))
  expect_equal(evidence(b), 4)
  expect_equal(evidence(b, log = TRUE), log(4))
  expect_equal(value(product_process(b), Inf), c(1, 1, 2, 2, 2, 4, 4, 4))
  expect_identical(n_pending(b), 2L)
  expect_identical(n_obs(b), 8L)
  expect_false(predictable(b))
  expect_output(print(b), "Completed batches: 2")
})

test_that("factors too large to represent survive on the log scale", {
  huge <- seqan:::log_scale_factor(function(x) rep(800, length(x)))
  ep <- product_process(batched(observations(), huge))
  update(ep, new_x = 1:3)
  expect_equal(value(ep, Inf, log = TRUE), c(800, 1600, 2400))
})

test_that("a product says what it is made of when printed", {
  ep <- product_process(batched(observations(), lr_x))
  expect_output(print(ep), "Factor: Observations, scored")
})
