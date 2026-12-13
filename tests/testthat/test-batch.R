# One e-value per batch: 2 if the batch sums to an even number, else 0.5
parity <- function(x) if (sum(x) %% 2 == 0) 2 else 0.5

test_that("batch checks its arguments", {
  expect_error(batch(1, size = 2), "function")
  expect_error(batch(parity, size = 0), "positive whole number")
  expect_error(batch(parity, size = 2.5), "positive whole number")
  expect_error(batch(parity, size = NA), "positive whole number")
  expect_identical(batch(parity, size = 3)@size, 3L)
})

test_that("a batched e-process holds observations until a batch completes", {
  ep <- product_process(batch(parity, size = 3))

  update(ep, new_x = c(1, 1))
  expect_equal(n_pending(ep), 2)
  expect_equal(n_obs(ep), 2)
  expect_equal(value(ep, Inf), c(1, 1))
  expect_equal(nrow(batches(ep)), 0)

  # 1 + 1 + 0 is even: the third observation completes the batch
  update(ep, new_x = c(0, 1))
  expect_equal(n_pending(ep), 1)
  expect_equal(n_obs(ep), 4)
  expect_equal(value(ep, Inf), c(1, 1, 2, 2))
  expect_equal(outcomes(ep), c(1, 1, 0))
})

test_that("the history has one entry per observation, repeated mid-batch", {
  ep <- product_process(batch(parity, size = 3))
  update(ep, new_x = c(1, 1, 0, 1, 0, 0, 2, 2, 2, 5))

  # Batch sums 2, 1, 6: e-values 2, 0.5, 2
  expect_equal(value(ep, Inf), c(1, 1, 2, 2, 2, 1, 1, 1, 2, 2))
  expect_equal(value(ep, Inf, log = TRUE), log(value(ep, Inf)))
  expect_equal(value(ep), 2)
  expect_equal(n_pending(ep), 1)
})

test_that("batching gives the same path however the data arrive", {
  x <- c(1, 1, 0, 1, 0, 0, 2, 2, 2, 5, 1)
  whole <- product_process(batch(parity, size = 3))
  update(whole, new_x = x)

  drip <- product_process(batch(parity, size = 3))
  for (obs in x) update(drip, new_x = obs)

  expect_equal(value(drip, Inf), value(whole, Inf))
  expect_equal(batches(drip), batches(whole))
  expect_equal(n_pending(drip), 2)
})

test_that("a batched rejection is timed at the completing observation", {
  ep <- product_process(batch(function(x) 30, size = 4))

  update(ep, new_x = 1:3)
  expect_equal(decision(level(ep)), "continue")

  update(ep, new_x = 4:6)
  expect_equal(decision(level(ep)), "reject_H0")
  expect_equal(stopping_time(level(ep)), 4)
  expect_equal(n_obs(ep), 6)
})

test_that("batches() logs each completed batch", {
  ep <- product_process(batch(parity, size = 2, data = "kept"))
  update(ep, new_x = c(1, 1, 1, 0, 3))
  log <- batches(ep)

  expect_s3_class(log, "data.frame")
  expect_equal(log$size, c(2L, 2L))
  expect_equal(log$n, c(2L, 4L))
  expect_equal(log$factor, c(2, 0.5))
  expect_equal(log$value, c(2, 1))
  expect_equal(log$data, list("kept", "kept"))

  expect_equal(
    last_batch(ep),
    list(size = 2L, n = 4L, factor = 0.5, value = 1, data = "kept")
  )
})

test_that("an e-process with nothing logged reports that cleanly", {
  ep <- product_process(batch(parity, size = 2))
  expect_null(outcomes(ep))
  expect_null(last_batch(ep))
  expect_equal(n_pending(ep), 0)
  expect_equal(nrow(batches(ep)), 0)
  expect_named(batches(ep), c("size", "n", "factor", "value", "data"))

  # A plain e-variable keeps no log at all
  plain <- product_process(function(x) rep(2, length(x)))
  update(plain, new_x = 1:3)
  expect_null(outcomes(plain))
  expect_equal(n_pending(plain), 0)
  expect_equal(nrow(batches(plain)), 0)
  expect_equal(next_batch(plain)$size, 1L)
})

test_that("conditional can choose the batch size from the past", {
  # First batch 2, then as many observations as the last batch's sum
  growing <- function(ep) {
    previous <- last_batch(ep)
    size <- if (is.null(previous)) 2 else previous$data$next_size
    batch(
      function(x) 2,
      size = size,
      data = list(next_size = sum(utils::tail(outcomes(ep), size)) + 3)
    )
  }
  ep <- product_process(batched(observations(), conditional = growing))
  update(ep, new_x = rep(1, 12))

  # The first batch is chosen with nothing scored, so it asks for 0 + 3 next
  expect_equal(batches(ep)$size[1:2], c(2L, 3L))
  expect_equal(batches(ep)$n[1:2], c(2L, 5L))
  expect_equal(value(ep, Inf)[1:5], c(1, 2, 2, 2, 4))
})

test_that("conditional is called once per batch", {
  calls <- 0L
  counting <- function(ep) {
    calls <<- calls + 1L
    batch(parity, size = 3)
  }
  ep <- product_process(batched(observations(), conditional = counting))

  update(ep, new_x = 1)
  update(ep, new_x = 1)
  expect_equal(calls, 1L)

  update(ep, new_x = c(1, 1))  # completes batch 1, starts batch 2
  expect_equal(calls, 2L)

  # Completes batches 2 and 3. With nothing left over, batch 4 is not chosen
  # until its first observation arrives.
  update(ep, new_x = c(1, 1, 1, 1, 1))
  expect_equal(calls, 3L)
  update(ep, new_x = 1)
  expect_equal(calls, 4L)
})

test_that("conditional never sees observations waiting for their batch", {
  seen <- list()
  spy <- function(ep) {
    seen[[length(seen) + 1L]] <<- outcomes(ep)
    batch(parity, size = 2)
  }
  ep <- product_process(batched(observations(), conditional = spy))
  update(ep, new_x = 1:5)

  # Chosen with 0, 2 and 4 observations scored, though all 5 had arrived
  expect_equal(seen, list(integer(0), 1:2, 1:4))
})

test_that("conditional sees the current value and carried data mid-update", {
  values <- numeric(0)
  carried <- list()
  spy <- function(ep) {
    values[length(values) + 1L] <<- evidence(ep, log = TRUE)
    carried[length(carried) + 1L] <<- list(last_batch(ep)$data)
    batch(function(x) 3, size = 2, data = length(values))
  }
  ep <- product_process(batched(observations(), conditional = spy))
  update(ep, new_x = 1:7)

  expect_equal(values, c(0, log(3), 2 * log(3), 3 * log(3)))
  expect_equal(carried, list(NULL, 1L, 2L, 3L))
})

test_that("next_batch() chooses ahead of the data, once", {
  calls <- 0L
  sized <- function(ep) {
    calls <<- calls + 1L
    batch(parity, size = 4, data = "plan")
  }
  ep <- product_process(batched(observations(), conditional = sized))

  expect_equal(next_batch(ep), list(size = 4L, data = "plan"))
  expect_equal(next_batch(ep)$size, 4L)
  expect_equal(calls, 1L)

  update(ep, new_x = 1:4)
  expect_equal(calls, 1L)
  expect_equal(nrow(batches(ep)), 1)

  expect_equal(next_batch(ep)$size, 4L)
  expect_equal(calls, 2L)
})

test_that("batches work on matrix rows", {
  # E-value of a batch: twice the share of the first column
  share <- function(x) 2 * sum(x[, 1]) / sum(x)
  rows <- rbind(c(3, 1), c(1, 1), c(1, 3), c(0, 2), c(4, 0))
  ep <- product_process(batch(share, size = 2))
  update(ep, new_x = rows)

  expect_equal(value(ep, Inf), c(1, 4 / 3, 4 / 3, 4 / 9, 4 / 9))
  expect_equal(outcomes(ep), rows[1:4, ])
  expect_equal(n_pending(ep), 1)
})

test_that("matrix rows reach a batched process through a stream", {
  share <- function(x) 2 * sum(x[, 1]) / sum(x)
  rows <- rbind(c(3, 1), c(1, 1), c(1, 3))
  ep <- product_process(
    batch(share, size = 2),
    stream = stream(vector_source(rows))
  )

  update(ep)
  expect_equal(value(ep, Inf), c(1, 4 / 3, 4 / 3))
  expect_equal(n_pending(ep), 1)

  # The next rows arrive later; the held row completes a batch with the first
  rows <- rbind(rows, c(0, 2), c(4, 0))
  update(ep)
  expect_equal(value(ep, Inf), c(1, 4 / 3, 4 / 3, 4 / 9, 4 / 9))
  expect_equal(outcomes(ep), rows[1:4, ])
  expect_equal(n_pending(ep), 1)
})

test_that("a batch e-variable must give a single e-value", {
  ep <- product_process(batch(function(x) rep(2, length(x)), size = 3))
  expect_error(update(ep, new_x = 1:3), "one value for its batch")
})

test_that("a failed batched update leaves the e-process unchanged", {
  fussy <- function(x) if (any(x < 0)) stop("bad data") else 2
  ep <- product_process(
    batched(observations(), conditional = function(b) batch(fussy, size = 2))
  )
  update(ep, new_x = c(1, 2, 3))

  # The first new batch (3, 4) is fine; the second (5, -1) fails
  expect_error(update(ep, new_x = c(4, 5, -1)), "bad data")
  expect_equal(n_obs(ep), 3)
  expect_equal(n_pending(ep), 1)
  expect_equal(value(ep, Inf), c(1, 2, 2))
  expect_equal(nrow(batches(ep)), 1)

  update(ep, new_x = c(4, 5))
  expect_equal(value(ep, Inf), c(1, 2, 2, 4, 4))
})

test_that("reset clears batches and pending observations", {
  ep <- product_process(batch(parity, size = 2))
  update(ep, new_x = 1:5)
  reset(ep)

  expect_null(outcomes(ep))
  expect_equal(n_pending(ep), 0)
  expect_equal(nrow(batches(ep)), 0)
  expect_identical(value(ep), 1)

  update(ep, new_x = c(1, 1))
  expect_equal(value(ep, Inf), c(1, 2))
})

test_that("the inspectors insist on a batched process", {
  expect_error(outcomes(counter()), "must be a batched")
  expect_error(batches(1), "must be a batched")
  flips <- observations()
  expect_error(
    batches(product_process(combine(\(x) x + 1, flips))), "must be a batched"
  )
})
