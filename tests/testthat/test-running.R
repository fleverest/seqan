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
