test_that("counter starts at zero with an empty history", {
  n_seen <- counter()

  expect_identical(value(n_seen), 0L)
  expect_identical(value(n_seen, Inf), integer(0))
  expect_identical(n_obs(n_seen), 0L)
})

test_that("counter counts directly fed data", {
  n_seen <- counter()
  update(n_seen, new_x = c(2, 1, 7))
  update(n_seen, new_x = c(-1, 5))

  expect_equal(value(n_seen), 5)
  expect_equal(value(n_seen, Inf), 1:5)
  expect_equal(n_obs(n_seen), 5)

  reset(n_seen)
  expect_identical(value(n_seen), 0L)
  expect_identical(value(n_seen, Inf), integer(0))
  expect_identical(n_obs(n_seen), 0L)
})

test_that("counter counts data from a stream", {
  x <- c(4, 2, 1)
  n_seen <- counter(stream(vector_source(x)))

  update(n_seen)
  expect_equal(n_obs(n_seen), 3)
  x <- c(x, 8, 9)
  update(n_seen)
  expect_equal(n_obs(n_seen), 5)
})

test_that("update needs data from somewhere", {
  expect_error(update(counter()), "new_x")
})

test_that("counter counts the rows of tabular data", {
  n_seen <- counter()
  update(n_seen, new_x = rbind(c(3, 1), c(2, 2), c(0, 4)))
  update(n_seen, new_x = data.frame(a = 1:2, b = 3:4))

  expect_equal(value(n_seen), 5)
  expect_equal(value(n_seen, Inf), 1:5)

  counts <- rbind(c(3, 1), c(2, 2))
  streamed <- counter(stream(vector_source(counts)))
  update(streamed)
  counts <- rbind(counts, c(0, 4))
  update(streamed)
  expect_equal(n_obs(streamed), 3)
})

# The data testsmart's RunningSummaries is tested on
x <- c(1.5, 2.5, 1.7, 1.0, 1.2, 2.1, 1.4, 1.8)

population_variance <- function(x) mean((x - mean(x))^2)

test_that("running_mean ends at the full mean", {
  average <- running_mean()
  update(average, new_x = x)
  expect_equal(value(average), mean(x))
  expect_equal(n_obs(average), 8)
})

test_that("running_mean's history is the partial means", {
  average <- running_mean()
  update(average, new_x = x)
  expect_equal(value(average, Inf), cumsum(x) / seq_along(x))
  expect_equal(value(average, 3), (cumsum(x) / seq_along(x))[6:8])
})

test_that("running_variance is the population variance of each prefix", {
  spread <- running_variance()
  update(spread, new_x = x)

  prefixes <- vapply(
    seq_along(x), function(k) population_variance(x[1:k]), numeric(1)
  )
  expect_equal(value(spread, Inf), prefixes)
  expect_equal(value(spread), population_variance(x))
  # Not R's sample variance, but a known multiple of it
  expect_equal(value(spread) * 8 / 7, var(x))
  expect_identical(value(spread, Inf)[1], 0)
})

test_that("running summaries do not depend on how the data are batched", {
  whole_mean <- running_mean()
  whole_var <- running_variance()
  update(whole_mean, new_x = x)
  update(whole_var, new_x = x)

  drip_mean <- running_mean()
  drip_var <- running_variance()
  for (chunk in list(x[1], x[2:4], numeric(0), x[5:8])) {
    update(drip_mean, new_x = chunk)
    update(drip_var, new_x = chunk)
  }

  expect_equal(value(drip_mean, Inf), value(whole_mean, Inf))
  expect_equal(value(drip_var, Inf), value(whole_var, Inf))
})

test_that("running_variance stays accurate far from zero", {
  # Mean of squares minus squared mean would lose every digit here
  shifted <- 1e9 + x
  spread <- running_variance()
  update(spread, new_x = shifted)
  expect_equal(value(spread), population_variance(x), tolerance = 1e-6)
})

test_that("running summaries are NaN before any data", {
  for (summary in list(running_mean(), running_variance())) {
    expect_identical(value(summary), NaN)
    expect_identical(value(summary, Inf), numeric(0))
    expect_identical(n_obs(summary), 0L)
  }
})

test_that("reset clears a running summary and rewinds its stream", {
  y <- x[1:3]
  average <- running_mean(stream(vector_source(y)))
  update(average)
  expect_equal(value(average), mean(y))

  reset(average)
  expect_identical(value(average), NaN)
  expect_identical(n_obs(average), 0L)

  update(average)
  expect_equal(value(average, Inf), cumsum(y) / 1:3)
})

test_that("running summaries follow a growing stream", {
  y <- x[1:3]
  average <- running_mean(stream(vector_source(y)))
  spread <- running_variance(stream(vector_source(y)))
  update(average)
  update(spread)

  y <- x
  update(average)
  update(spread)
  expect_equal(value(average), mean(x))
  expect_equal(value(spread), population_variance(x))
})

test_that("a stream can turn records into the numbers to summarise", {
  ballots <- data.frame(id = 1:4, vote = c("a", "b", "a", "a"))
  share <- running_mean(stream(
    vector_source(ballots),
    transform_records = function(x) as.numeric(x$vote == "a")
  ))
  update(share)
  expect_equal(value(share, Inf), c(1, 1 / 2, 2 / 3, 3 / 4))
})

test_that("running summaries reject what they cannot summarise", {
  expect_error(update(running_mean(), new_x = c("a", "b")), "numeric")
  expect_error(update(running_mean(), new_x = cbind(1:2, 3:4)), "numeric")
  expect_error(update(running_variance(), new_x = c(1, NA)), "missing")
  expect_error(update(running_mean()), "new_x")

  # A rejected update changes nothing
  average <- running_mean()
  update(average, new_x = c(1, 3))
  expect_error(update(average, new_x = c(5, NA)), "missing")
  expect_equal(value(average, Inf), c(1, 2))
})

test_that("running summaries work with stopping rules", {
  average <- running_mean()
  update(average, new_x = c(1, 1, 4, 6, 8))  # means 1, 1, 2, 3, 4
  expect_identical(stopping_time(above(2.5), average), 4L)

  frozen <- stopped(average, stopping_time = above(2.5))
  expect_equal(value(frozen), 3)
})

test_that("remaining_mean starts at the population mean", {
  left <- remaining_mean(pop_size = 8, pop_mean = 2)
  expect_identical(value(left), 2)
  expect_identical(value(left, Inf), numeric(0))
  expect_identical(n_obs(left), 0L)
})

test_that("remaining_mean is the mean of what has not been sampled", {
  left <- remaining_mean(pop_size = length(x), pop_mean = mean(x))
  update(left, new_x = x[1:3])
  update(left, new_x = x[4:7])

  still_out <- vapply(1:7, function(k) mean(x[-(1:k)]), numeric(1))
  expect_equal(value(left, Inf), still_out)
  # With all but one sampled, what is left is the last value itself
  expect_equal(value(left), x[8])
})

test_that("remaining_mean has nothing left once the population is sampled", {
  left <- remaining_mean(pop_size = length(x), pop_mean = mean(x))
  update(left, new_x = x)

  expect_equal(n_obs(left), length(x))
  expect_identical(value(left), NaN)

  # Also when rounding leaves a little of the total over: here 3 * 0.3 and
  # 0.1 + 0.2 + 0.6 differ in the last digit, so the division would give -Inf
  inexact <- remaining_mean(pop_size = 3, pop_mean = 0.3)
  update(inexact, new_x = c(0.1, 0.2, 0.6))
  expect_identical(value(inexact), NaN)
})

test_that("remaining_mean refuses more than the population holds", {
  left <- remaining_mean(pop_size = 4, pop_mean = 0.5)
  update(left, new_x = c(1, 0, 1))

  expect_error(update(left, new_x = c(0, 1)), "3 of the population of 4")
  expect_equal(n_obs(left), 3)
  expect_equal(value(left, Inf), c(1 / 3, 1 / 2, 0))

  update(left, new_x = 0)
  expect_equal(n_obs(left), 4)
})

test_that("remaining_mean follows a hypothesised mean", {
  # An urn of 10 balls, 5 red under the null
  still_red <- remaining_mean(pop_size = 10, pop_mean = 0.5)
  update(still_red, new_x = c(1, 1, 0, 1))
  expect_equal(value(still_red, Inf), c(4 / 9, 3 / 8, 3 / 7, 2 / 6))

  reset(still_red)
  expect_identical(value(still_red), 0.5)
  expect_identical(n_obs(still_red), 0L)
})

test_that("remaining_mean checks its arguments and data", {
  expect_error(remaining_mean(pop_size = 0, pop_mean = 1), "pop_size")
  expect_error(remaining_mean(pop_size = 2.5, pop_mean = 1), "pop_size")
  expect_error(remaining_mean(pop_size = 5, pop_mean = c(1, 2)), "pop_mean")
  expect_error(
    update(remaining_mean(pop_size = 5, pop_mean = 1), new_x = "a"),
    "numeric"
  )
})

test_that("running_max() and running_min() track the extremes so far", {
  x <- observations()
  highest <- running_max(x)
  lowest <- running_min(x)
  expect_identical(value(highest), -Inf)
  expect_identical(value(lowest), Inf)

  data <- c(3, 1, 4, 1, 5, 9, 2, 6)
  update(x, new_x = data[1:3])
  update(x, new_x = data[4:8])
  expect_equal(value(highest, Inf), cummax(data))
  expect_equal(value(lowest, Inf), cummin(data))

  # Fed directly, and one at a time
  direct <- running_max()
  for (value in data) update(direct, new_x = value)
  expect_equal(value(direct, Inf), cummax(data))

  reset(x)
  expect_identical(value(highest), -Inf)
  expect_error(
    {
      labels <- running_max(observations())
      update(labels, new_x = c("a", "b"))
      value(labels)
    },
    "numbers"
  )
})

test_that("one over the running maximum of a product is its p-value", {
  ep <- product_process(function(x) x)
  p <- 1 / running_max(ep)
  update(ep, new_x = c(0.5, 4, 0.5, 10, 0.1))
  expect_equal(value(ep, Inf), c(0.5, 2, 1, 10, 1))
  expect_equal(value(p, Inf), c(2, 0.5, 0.5, 0.1, 0.1))
  expect_identical(
    stopping_time(below(0.1), p), stopping_time(above(10), ep)
  )
})
