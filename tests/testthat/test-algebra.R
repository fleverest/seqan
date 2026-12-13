test_that("observations is the data as a process", {
  x <- observations()
  expect_identical(n_obs(x), 0L)
  expect_identical(value(x), NA)
  expect_identical(value(x, Inf), numeric(0))

  update(x, new_x = c(1, 0, 1))
  update(x, new_x = 1)
  expect_equal(value(x, Inf), c(1, 0, 1, 1))
  expect_equal(value(x), 1)
  expect_equal(value(x, 2), c(1, 1))
  expect_equal(n_obs(x), 4)

  reset(x)
  expect_identical(n_obs(x), 0L)
})

test_that("observations can be fed from a stream", {
  ballots <- c(1, 2, 3)
  x <- observations(stream(vector_source(ballots)))
  update(x)
  ballots <- c(ballots, 1, 1)
  update(x)
  expect_equal(value(x, Inf), c(1, 2, 3, 1, 1))

  reset(x)
  update(x)
  expect_equal(n_obs(x), 5)
})

test_that("lag gives the value before each observation", {
  x <- observations()
  total <- running_sum(x)
  before <- lag(total)

  # Before any data, a lagged process is at the starting value of the other
  expect_identical(value(before), 0)
  expect_identical(value(before, Inf), numeric(0))

  update(before, new_x = c(1, 0, 1, 1))
  expect_equal(value(total, Inf), c(1, 1, 2, 3))
  expect_equal(value(before, Inf), c(0, 1, 1, 2))
  expect_equal(n_obs(before), 4)

  expect_equal(value(lag(total, k = 2), Inf), c(0, 0, 1, 1))
  expect_equal(value(lag(total, k = 9), Inf), c(0, 0, 0, 0))
  expect_error(lag(total, k = 0), "positive whole number")
})

test_that("lag works on processes that receive data themselves", {
  bets <- product_process(function(x) ifelse(x == 1, 2, 0.5))
  before <- lag(bets)
  update(before, new_x = c(1, 1, 0))

  expect_equal(value(bets, Inf), c(2, 4, 2))
  expect_equal(value(before, Inf), c(1, 2, 4))
})

test_that("combine applies a function at each observation", {
  x <- observations()
  a <- running_sum(x)
  b <- combine(\(x) 10 * x, x)

  smaller <- combine(min, a, b)
  update(smaller, new_x = c(1, 0, 1, 1))
  expect_equal(value(a, Inf), c(1, 1, 2, 3))
  expect_equal(value(b, Inf), c(10, 0, 10, 10))
  expect_equal(value(smaller, Inf), c(1, 0, 2, 3))
})

test_that("combine can call a vectorised function once", {
  x <- observations()
  a <- running_sum(x)
  b <- combine(\(x) 10 * x, x, vectorised = TRUE)
  calls <- 0L
  counted <- function(a, b) {
    calls <<- calls + 1L
    pmin(a, b)
  }
  smaller <- combine(counted, a, b, vectorised = TRUE)
  update(smaller, new_x = c(1, 0, 1, 1))
  calls <- 0L

  expect_equal(value(smaller, Inf), c(1, 0, 2, 3))
  expect_equal(calls, 1L)

  # min is not vectorised: it gives one number for four observations
  collapsed <- combine(min, a, b, vectorised = TRUE)
  expect_error(value(collapsed), "1 values for 4 observations")
})

test_that("combine takes its processes in order, by name, or as a list", {
  x <- observations()
  one <- combine(\(x) x + 1, x)
  ten <- combine(\(x) x * 10, x)
  update(x, new_x = c(1, 2))

  expect_equal(value(combine(\(a, b) a - b, one, ten), Inf), c(-8, -17))
  expect_equal(value(combine(\(a, b) a - b, b = one, a = ten), Inf), c(8, 17))
  expect_equal(value(combine(\(a, b) a - b, list(one, ten)), Inf), c(-8, -17))
})

test_that("combine starts from the starting values of its processes", {
  x <- observations()
  ratio <- combine(\(sum, t) (5 + sum) / (10 + t), running_sum(x), counter(x))
  expect_equal(value(ratio), 0.5)

  # No starting value can be worked out from the data alone
  expect_identical(value(combine(\(x) x + 1, x)), NA_real_)
})

test_that("combine works on the rows of tabular observations", {
  rows <- observations()
  share <- combine(\(row) row$a / (row$a + row$b), rows)
  update(share, new_x = data.frame(a = c(3, 1), b = c(1, 1)))
  update(share, new_x = data.frame(a = 0, b = 4))
  expect_equal(value(share, Inf), c(0.75, 0.5, 0))
})

test_that("combine checks what it is given and what f returns", {
  x <- observations()
  expect_error(combine(1, x), "must be a function")
  expect_error(combine(sum), "at least one process")
  expect_error(combine(sum, 1), "must be a process")

  pair <- combine(\(x) c(x, x), x)
  update(pair, new_x = 1:2)
  expect_error(value(pair), "single value at each observation")
})

test_that("running folds a function over a process", {
  x <- observations()
  recent <- running(x, \(mean, x) 0.5 * mean + 0.5 * x, start = 1)
  expect_identical(value(recent), 1)

  update(recent, new_x = c(0, 1, 1))
  expect_equal(value(recent, Inf), c(0.5, 0.75, 0.875))
  expect_error(running(1, sum, start = 0), "must be a process")
})

test_that("summaries of a process match the ones fed directly", {
  data <- c(1.5, 2.5, 1.7, 1.0, 1.2, 2.1, 1.4, 1.8)
  x <- observations()
  update(x, new_x = data)

  fed <- list(running_mean(), running_variance(), counter(),
              remaining_mean(pop_size = 20, pop_mean = 1.5))
  built <- list(running_mean(x), running_variance(x), counter(x),
                remaining_mean(x, pop_size = 20, pop_mean = 1.5))
  for (i in seq_along(fed)) {
    update(fed[[i]], new_x = data)
    expect_equal(value(built[[i]], Inf), value(fed[[i]], Inf))
    reset(fed[[i]])
  }
  expect_equal(value(running_sum(x), Inf), cumsum(data))

  # ... and start from the same place
  reset(x)
  for (i in seq_along(fed)) {
    expect_equal(value(built[[i]]), value(fed[[i]]))
  }
  expect_identical(value(running_sum(x)), 0)
})

test_that("running_sum can be fed directly or from a stream", {
  total <- running_sum()
  update(total, new_x = c(1, 2, 3))
  expect_equal(value(total, Inf), c(1, 3, 6))

  data <- c(4, 5)
  streamed <- running_sum(stream(vector_source(data)))
  update(streamed)
  expect_equal(value(streamed), 9)
})

test_that("summaries say what they cannot summarise", {
  x <- observations()
  expect_error(running_mean("a"), "process or a stream")
  expect_error(
    running_mean(x, stream = stream(vector_source(c(1, 2)))),
    "cannot also have a stream"
  )

  update(x, new_x = c("a", "b"))
  expect_error(value(running_sum(x)), "process of numbers")

  y <- observations()
  left <- remaining_mean(y, pop_size = 2, pop_mean = 0.5)
  update(left, new_x = c(1, 0))
  expect_identical(value(left), NaN)
  update(left, new_x = 1)
  expect_error(value(left), "population holds only 2")
})

test_that("product_process takes its factors from a process", {
  x <- observations()
  factor <- combine(\(x) ifelse(x == 1, 1.4, 0.6), x)
  bets <- product_process(factor)

  expect_identical(value(bets), 1)
  expect_identical(value(bets, Inf), numeric(0))

  data <- c(1, 1, 0, 1)
  update(bets, new_x = data)
  expect_equal(value(bets, Inf), cumprod(c(1.4, 1.4, 0.6, 1.4)))
  expect_equal(value(bets, log = TRUE), sum(log(c(1.4, 1.4, 0.6, 1.4))))
  expect_equal(n_obs(bets), 4)
  expect_equal(n_pending(bets), 0)
  expect_null(outcomes(bets))

  # The same thing as a product process given the function directly
  plain <- product_process(function(x) ifelse(x == 1, 1.4, 0.6))
  update(plain, new_x = data)
  expect_equal(value(bets, Inf), value(plain, Inf))

  reset(bets)
  expect_identical(value(bets), 1)
  expect_identical(n_obs(x), 0L)
})

test_that("a product of a factor process is absorbed by an infinite factor", {
  x <- observations()
  bets <- product_process(combine(\(x) c(2, Inf, 0, 3)[x], x))
  update(bets, new_x = 1:4)
  expect_equal(value(bets, Inf), c(2, Inf, Inf, Inf))
})

test_that("a product of a factor process checks its factors", {
  x <- observations()
  data <- c(1, 2)
  expect_error(
    product_process(combine(identity, x), stream = stream(vector_source(data))),
    "cannot have a stream"
  )
  negative <- product_process(combine(\(x) -x, x))
  update(negative, new_x = 1)
  expect_error(value(negative), "non-negative")

  undefined <- product_process(combine(\(x) x / x, x))
  update(undefined, new_x = 0)
  expect_error(value(undefined), "missing or undefined")
})

test_that("every part of a graph is fed once, whichever part is updated", {
  x <- observations()
  total <- running_sum(x)
  doubled <- combine(\(a, b) a + b, total, total)

  # Updating a part reaches the shared observations, so the rest keeps step
  update(total, new_x = c(1, 2))
  expect_equal(value(doubled, Inf), c(2, 6))
  update(doubled, new_x = 3)
  expect_equal(value(x, Inf), c(1, 2, 3))
  expect_equal(value(doubled, Inf), c(2, 6, 12))
})

test_that("processes fed separately must keep the same clock", {
  a <- running_sum()
  b <- running_sum()
  both <- combine(sum, a, b)
  update(a, new_x = 1)
  expect_error(value(both), "different numbers of observations")
})

test_that("values follow the data through updates and resets", {
  x <- observations()
  total <- running_sum(x)
  twice <- combine(\(a, b) a + b, total, lag(total))

  update(twice, new_x = c(1, 2))
  expect_equal(value(twice, Inf), c(1, 4))
  update(twice, new_x = 3)
  expect_equal(value(twice, Inf), c(1, 4, 9))

  # The same number of observations, but different ones
  reset(twice)
  update(twice, new_x = c(5, 5, 5))
  expect_equal(value(twice, Inf), c(5, 15, 25))
})

test_that("an error part-way leaves later evaluations working", {
  x <- observations()
  fussy <- combine(\(x) if (x < 0) stop("bad value") else x, x)
  update(fussy, new_x = c(1, -1))
  expect_error(value(fussy), "bad value")

  reset(fussy)
  update(fussy, new_x = c(1, 2))
  expect_equal(value(fussy, Inf), c(1, 2))
})

test_that("a path is worked out once until the data change", {
  calls <- 0L
  x <- observations()
  # Counts the times it is given a whole path (not a single starting value)
  counted <- combine(
    \(x) {
      if (length(x) > 1L) calls <<- calls + 1L
      x
    },
    x, vectorised = TRUE
  )
  twice <- combine(\(a, b) a + b, counted, lag(counted))
  update(twice, new_x = c(1, 2, 3))

  value(twice)
  value(twice, Inf)
  print(sequential_test(twice, reject = above(100))) |> capture.output()
  expect_equal(calls, 1L)

  update(twice, new_x = 4)
  expect_equal(value(twice, Inf), c(NA, 3, 5, 7))
  expect_equal(calls, 2L)

  reset(twice)
  expect_identical(value(twice, Inf), numeric(0))
})

test_that("data reaching one graph does not disturb another's values", {
  x <- observations()
  y <- observations()
  sum_x <- running_sum(x)
  sum_y <- running_sum(y)
  update(sum_x, new_x = c(1, 2))
  expect_equal(value(sum_x), 3)

  update(sum_y, new_x = c(10, 20))
  expect_equal(value(sum_x), 3)
  expect_equal(value(sum_y), 30)
  reset(sum_y)
  expect_equal(value(sum_x, Inf), c(1, 3))
})

test_that("min_process and mean_process take a list", {
  x <- observations()
  parts <- list(combine(\(x) x + 1, x), combine(\(x) 3 - x, x))
  update(x, new_x = c(0, 2))

  expect_equal(value(min_process(parts), Inf), c(1, 1))
  expect_equal(value(mean_process(parts), Inf), c(2, 2))
  expect_error(min_process(list(parts[[1]])), "at least two")
})

# --- ALPHA and a plurality audit, as in the vignette ---------------------------

# Stark's shrink-trunc estimator, as in SHANGRLA
shrink_trunc <- function(total, seen, var, m, eta0, mu = 1 / 2, u = 1,
                         c = (eta0 - mu) / 2 - .Machine$double.eps,
                         d = 100, f = 0, minsd = 1e-6) {
  eps <- .Machine$double.eps
  if (u - c < mu + c) c <- (u - c) / 2
  sd <- ifelse(seen < 2, 1, pmax(sqrt(var), minsd))
  eta <- ((d * eta0 + total) / (d + seen) + u * f / sd) / (1 + f / sd)
  tol <- c / sqrt(d + seen)
  pmin(pmax(eta, m * (1 + eps) + tol), u * (1 - eps) - tol)
}

alpha_term <- function(x, m, eta, u = 1) {
  term <- ifelse(x == 0, 0, x / m) * (eta - m) / (u - m) + (u - eta) / (u - m)
  term[m >= u] <- 1
  term[m < 0] <- Inf
  term
}

alpha_mart <- function(x, N, mu = 1 / 2, u = 1, estim_mean = shrink_trunc,
                       ...) {
  total <- lag(running_sum(x))
  seen <- lag(counter(x))
  var <- lag(running_variance(x))
  m <- lag(remaining_mean(x, pop_size = N, pop_mean = mu))

  eta <- combine(
    \(total, seen, var, m) {
      estim_mean(total, seen, var, m, mu = mu, u = u, ...)
    },
    total, seen, var, m, vectorised = TRUE
  )
  term <- combine(
    \(x, m, eta) alpha_term(x, m, eta, u = u),
    x, m, eta, vectorised = TRUE
  )
  product_process(term)
}

# ALPHA written out as a loop over draws, for comparison (u = 1)
alpha_by_hand <- function(x, eta0, N, mu = 1 / 2, d = 100, f = 0,
                          minsd = 1e-6) {
  eps <- .Machine$double.eps
  c <- (eta0 - mu) / 2 - eps
  wealth <- 1
  path <- numeric(length(x))
  for (j in seq_along(x)) {
    past <- x[seq_len(j - 1)]
    m <- (N * mu - sum(past)) / (N - j + 1)
    sd <- if (j < 3) 1 else max(sqrt(mean((past - mean(past))^2)), minsd)
    eta <- ((d * eta0 + sum(past)) / (d + j - 1) + f / sd) / (1 + f / sd)
    tol <- c / sqrt(d + j - 1)
    eta <- min(max(eta, m * (1 + eps) + tol), 1 - eps - tol)
    wealth <- wealth * (x[j] / m * (eta - m) / (1 - m) + (1 - eta) / (1 - m))
    path[j] <- wealth
  }
  path
}

test_that("ALPHA built from processes matches ALPHA written as a loop", {
  set.seed(11)
  scores <- sample(rep(c(1, 0), c(560, 440)))[1:400]

  mart <- alpha_mart(observations(), eta0 = 0.56, N = 1000)
  update(mart, new_x = scores[1:150])
  update(mart, new_x = scores[151:400])

  expect_equal(value(mart, Inf), alpha_by_hand(scores, 0.56, N = 1000))
  expect_identical(
    stopping_time(above(20), mart),
    which(alpha_by_hand(scores, 0.56, N = 1000) >= 20)[1]
  )
})

test_that("ALPHA recognises a null that has become impossible", {
  # Three balls, null mean 1/3: a second 1 cannot happen under the null
  mart <- alpha_mart(observations(), eta0 = 0.9, N = 3, mu = 1 / 3)
  update(mart, new_x = c(1, 1))
  expect_equal(value(mart), Inf)
})

test_that("a plurality audit is the minimum of stopped pairwise martingales", {
  assorter <- function(winner, loser) {
    \(ballot) (1 + (ballot == winner) - (ballot == loser)) / 2
  }
  N <- 2000
  reported <- c(0.5, 0.3, 0.2)
  tau <- above(20)

  ballots <- observations()
  pairwise <- lapply(2:3, function(loser) {
    scores <- combine(assorter(1, loser), ballots)
    eta0 <- (1 + reported[1] - reported[loser]) / 2
    stopped(alpha_mart(scores, eta0 = eta0, N = N), stopping_time = tau)
  })
  audit <- sequential_test(min_process(pairwise), reject = tau)

  set.seed(3)
  drawn <- sample(rep(1:3, N * reported))[1:600]
  update(audit, new_x = drawn[1:12])
  expect_equal(decision(audit), "continue")
  update(audit, new_x = drawn[13:600])

  by_hand <- lapply(2:3, function(loser) {
    path <- alpha_by_hand(
      assorter(1, loser)(drawn), (1 + reported[1] - reported[loser]) / 2, N
    )
    stop_at <- which(path >= 20)[1]
    if (!is.na(stop_at)) path[stop_at:length(path)] <- path[stop_at]
    list(path = path, stop_at = stop_at)
  })
  expect_equal(value(audit, Inf), pmin(by_hand[[1]]$path, by_hand[[2]]$path))
  expect_equal(decision(audit), "reject_H0")
  expect_equal(
    stopping_time(audit),
    max(by_hand[[1]]$stop_at, by_hand[[2]]$stop_at)
  )
  # One set of ballots feeds both martingales
  expect_equal(n_obs(ballots), 600)
})

test_that("ALPHA with shrinkage towards the upper bound matches the loop", {
  set.seed(12)
  scores <- sample(rep(c(1, 0.5, 0), c(300, 100, 200)))[1:300]
  mart <- alpha_mart(observations(), eta0 = 0.58, N = 600, f = 0.1)
  update(mart, new_x = scores)
  expect_equal(
    value(mart, Inf), alpha_by_hand(scores, 0.58, N = 600, f = 0.1)
  )
})

test_that("ALPHA is the same whether its functions are vectorised or not", {
  slow_term <- function(x, m, eta) {
    if (m < 0) return(Inf)
    if (m >= 1) return(1)
    (if (x == 0) 0 else x / m) * (eta - m) / (1 - m) + (1 - eta) / (1 - m)
  }
  slow <- function(x, eta0, N) {
    m <- lag(remaining_mean(x, pop_size = N, pop_mean = 0.5))
    eta <- combine(
      \(total, seen, var, m) shrink_trunc(total, seen, var, m, eta0 = eta0),
      lag(running_sum(x)), lag(counter(x)), lag(running_variance(x)), m
    )
    product_process(combine(slow_term, x, m, eta))
  }
  set.seed(5)
  scores <- sample(rep(c(1, 0, 0.5), c(300, 200, 100)))[1:250]
  a <- slow(observations(), 0.58, N = 600)
  b <- alpha_mart(observations(), eta0 = 0.58, N = 600)
  update(a, new_x = scores)
  update(b, new_x = scores)
  expect_equal(value(a, Inf), value(b, Inf))
})

test_that("ALPHA stands still once the null is certain", {
  # After five 0s from a population of 10 with mean 1/2, the rest must all be 1
  mart <- alpha_mart(observations(), eta0 = 0.7, N = 10)
  update(mart, new_x = c(0, 0, 0, 0, 0, 1, 1))
  path <- value(mart, Inf)
  expect_false(anyNA(path))
  expect_equal(path[6:7], path[c(5, 5)])
})

# --- Minimum and weighted mean of several processes ----------------------------

# Fair coin against p = 0.7: factors 1.4 (heads) and 0.6 (tails)
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
# A bolder bet on heads: factors 1.8 and 0.2
bold <- function(x) ifelse(x == 1, 1.8, 0.2)

x <- c(1, 0, 1, 1, 0, 1)

test_that("min_process is the minimum of its components at each observation", {
  low <- min_process(product_process(lr), product_process(bold))
  update(low, new_x = x)

  expect_equal(value(low, Inf), pmin(cumprod(lr(x)), cumprod(bold(x))))
  expect_equal(value(low), min(prod(lr(x)), prod(bold(x))))
  expect_equal(value(low, Inf, log = TRUE),
               log(pmin(cumprod(lr(x)), cumprod(bold(x)))))
  expect_equal(n_obs(low), 6)
})

test_that("mean_process is the weighted mean of its components", {
  hedged <- mean_process(
    product_process(lr), product_process(bold), weights = c(0.25, 0.75)
  )
  update(hedged, new_x = x)

  expected <- 0.25 * cumprod(lr(x)) + 0.75 * cumprod(bold(x))
  expect_equal(value(hedged, Inf), expected)
  expect_equal(value(hedged), expected[6])
  expect_equal(value(hedged, Inf, log = TRUE), log(expected))
})

test_that("mean_process weights are equal by default", {
  even <- mean_process(product_process(lr), product_process(bold))
  update(even, new_x = x)
  expect_equal(value(even), (prod(lr(x)) + prod(bold(x))) / 2)
  expect_equal(even@weights, c(0.5, 0.5))
})

test_that("combined processes start where their components do", {
  low <- min_process(product_process(lr), product_process(bold))
  hedged <- mean_process(product_process(lr), product_process(bold))

  expect_identical(value(low), 1)
  expect_identical(value(hedged), 1)
  expect_identical(value(hedged, log = TRUE), 0)
  expect_identical(value(low, Inf), numeric(0))
  expect_equal(n_obs(low), 0)
})

test_that("a process shared by several components is fed once", {
  ep <- product_process(lr)
  low <- min_process(ep, stopped(ep, stopping_time = after(2)))
  update(low, new_x = c(1, 1, 1, 0, 0))

  expect_equal(n_obs(ep), 5)
  expect_equal(value(low, Inf), pmin(cumprod(lr(c(1, 1, 1, 0, 0))), 1.4^2))
})

test_that("resetting a combined process resets what is underneath", {
  a <- product_process(lr)
  b <- product_process(bold)
  low <- min_process(a, b)
  update(low, new_x = x)

  reset(low)
  expect_equal(n_obs(a), 0)
  expect_equal(n_obs(b), 0)
  expect_identical(value(low), 1)
})

test_that("components must share a clock", {
  a <- product_process(lr)
  b <- product_process(bold)
  low <- min_process(a, b)
  update(a, new_x = 1)
  expect_error(value(low), "different numbers of observations")
})

test_that("the minimum of stopped e-processes gives an intersection-union test", {
  # The first reaches 3 at observation 4 and then falls; the second reaches 3
  # only at observation 8. They are never above 3 together.
  path_a <- c(1.5, 2, 2.5, 3.5, 1, 1, 1, 1, 1)
  path_b <- c(1, 1, 1, 1, 1, 1.5, 2, 3.2, 2)
  ratios <- function(path) path / c(1, path[-length(path)])
  a <- product_process(function(x) x[, 1])
  b <- product_process(function(x) x[, 2])
  tau <- above(3)

  plain <- min_process(a, b)
  iut <- sequential_test(
    min_process(
      stopped(a, stopping_time = tau),
      stopped(b, stopping_time = tau)
    ),
    reject = tau
  )
  update(iut, new_x = cbind(ratios(path_a), ratios(path_b)))

  expect_equal(value(a, Inf), path_a)
  expect_equal(value(b, Inf), path_b)
  expect_identical(stopping_time(tau, plain), NA_integer_)
  expect_equal(decision(iut), "reject_H0")
  expect_identical(stopping_time(iut), 8L)
})

test_that("mean_process copes with values too large for the natural scale", {
  huge <- product_process(function(x) rep(exp(500), length(x)))
  small <- product_process(lr)
  hedged <- mean_process(huge, small, weights = c(0.5, 0.5))
  update(hedged, new_x = c(1, 1))

  expect_equal(value(hedged, log = TRUE), 1000 + log(0.5))
  expect_identical(stopping_time(above(1e300), hedged), 2L)
})

test_that("mean_process ignores components with zero weight", {
  infinite <- product_process(function(x) rep(Inf, length(x)))
  hedged <- mean_process(infinite, product_process(lr), weights = c(0, 1))
  update(hedged, new_x = c(1, 1))
  expect_equal(value(hedged), 1.4^2)
  expect_equal(value(hedged, log = TRUE), 2 * log(1.4))
})

test_that("an infinite component makes the mean infinite", {
  e <- function(x) c(2, Inf)[x]
  hedged <- mean_process(product_process(e), product_process(lr))
  update(hedged, new_x = c(1, 2))
  expect_equal(value(hedged, Inf), c((2 + 1.4) / 2, Inf))
  expect_equal(value(hedged, log = TRUE), Inf)
})

test_that("combined processes work for processes that are not products", {
  low <- min_process(counter(), stopped(counter(), stopping_time = after(2)))
  update(low, new_x = 1:4)
  expect_equal(value(low, Inf), c(1, 2, 2, 2))

  average <- mean_process(counter(), product_process(function(x) x))
  update(average, new_x = c(2, 3))
  expect_equal(value(average, Inf), c((1 + 2) / 2, (2 + 6) / 2))
})

test_that("combined processes check their arguments", {
  ep <- product_process(lr)
  expect_error(min_process(ep), "at least two")
  expect_error(mean_process(ep), "at least two")
  expect_error(min_process(ep, lr), "must be a process")
  expect_error(mean_process(ep, ep, weights = c(0.5, 0.6)), "sum to 1")
  expect_error(mean_process(ep, ep, weights = c(-0.5, 1.5)), "non-negative")
  expect_error(mean_process(ep, ep, weights = 1), "one per component")
})

test_that("combined processes print their components", {
  hedged <- mean_process(
    product_process(lr), product_process(bold), weights = c(0.25, 0.75)
  )
  expect_output(print(hedged), "Weighted mean of 2 processes")
  expect_output(print(hedged), "weight 0.75")
  expect_output(print(min_process(counter(), counter())),
                "Minimum of 2 processes")
})
