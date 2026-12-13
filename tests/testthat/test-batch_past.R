test_that("a conditional function is given the past, not the process", {
  given <- NULL
  rule <- function(past) {
    given <<- past
    batch(function(x) 2, size = 2, data = "kept")
  }
  b <- batched(observations(), conditional = rule)
  update(b, new_x = 1:5)

  expect_false(S7::S7_inherits(given, process))
  expect_equal(outcomes(given), 1:4)
  expect_equal(evidence(given), 4)
  expect_equal(evidence(given, log = TRUE), log(4))
  expect_equal(last_batch(given)$data, "kept")
  expect_equal(batches(given), batches(b))
  expect_output(print(given), "Completed batches: 2")
})

test_that("the past shows a rule exactly what came before its batch", {
  seen <- list()
  rule <- function(past) {
    seen[[length(seen) + 1L]] <<- list(
      scored = outcomes(past), evidence = evidence(past),
      batches = nrow(batches(past))
    )
    batch(function(x) 3, size = 2)
  }
  b <- batched(observations(), conditional = rule)
  update(b, new_x = 1:7)

  expect_equal(
    lapply(seen, `[[`, "scored"), list(integer(0), 1:2, 1:4, 1:6)
  )
  expect_equal(vapply(seen, `[[`, 1, "evidence"), c(1, 3, 9, 27))
  expect_equal(vapply(seen, `[[`, 1L, "batches"), 0:3)
})

test_that("the past refuses what would not be the past", {
  tried <- list()
  rule <- function(past) {
    attempt <- function(expr) tryCatch(expr, error = conditionMessage)
    tried <<- list(
      value = attempt(value(past)),
      log_value = attempt(value(past, log = TRUE)),
      n_obs = attempt(n_obs(past)),
      n_pending = attempt(n_pending(past)),
      next_batch = attempt(next_batch(past)),
      update = attempt(update(past, new_x = 1)),
      reset = attempt(reset(past)),
      predictable = attempt(predictable(past))
    )
    function(x) rep(1, length(x))
  }
  m <- product_process(batched(observations(), conditional = rule))
  update(m, new_x = 1)

  for (what in names(tried)) {
    expect_match(tried[[what]], "not available inside a conditional", info = what)
  }
  expect_match(tried$value, "evidence()", fixed = TRUE)
  expect_match(tried$n_obs, "outcomes()", fixed = TRUE)
  # The process itself still answers
  expect_equal(value(m), 1)
  expect_identical(n_obs(m), 1L)
})

test_that("a rule written for the old interface fails loudly", {
  old_rule <- function(ep) {
    size <- if (value(ep, log = TRUE) > 1) 3L else 7L
    batch(function(x) 2, size = size)
  }
  m <- product_process(batched(observations(), conditional = old_rule))
  expect_error(update(m, new_x = 1:3), "Use evidence")
  expect_identical(n_obs(m), 0L)
})
