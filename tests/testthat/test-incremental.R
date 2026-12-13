# A process built from other processes extends its path as data arrive. However
# the data are split up, and whenever the values are read, the path must be
# the one that feeding all the data at once gives.

# --- Helpers -------------------------------------------------------------------

inc_shrink_trunc <- function(total, seen, var, m, eta0, mu = 1 / 2, u = 1,
                             d = 100, minsd = 1e-6) {
  eps <- .Machine$double.eps
  c <- (eta0 - mu) / 2 - eps
  eta <- (d * eta0 + total) / (d + seen)
  tol <- c / sqrt(d + seen)
  # `var` is used only to make the estimate depend on every summary
  spread <- ifelse(seen < 2, 1, pmax(sqrt(var), minsd))
  eta <- eta + 0 * spread
  pmin(pmax(eta, m * (1 + eps) + tol), u * (1 - eps) - tol)
}

inc_alpha_term <- function(x, m, eta, u = 1) {
  term <- ifelse(x == 0, 0, x / m) * (eta - m) / (u - m) + (u - eta) / (u - m)
  term[m >= u] <- 1
  term[m < 0] <- Inf
  term
}

# ALPHA as in test-algebra.R, with each combine() vectorised or not
inc_alpha <- function(x, eta0, N, vectorised_eta, vectorised_term) {
  total <- lag(running_sum(x))
  seen <- lag(counter(x))
  var <- lag(running_variance(x))
  m <- lag(remaining_mean(x, pop_size = N, pop_mean = 1 / 2))
  eta <- combine(
    \(total, seen, var, m) inc_shrink_trunc(total, seen, var, m, eta0 = eta0),
    total, seen, var, m, vectorised = vectorised_eta
  )
  term <- combine(inc_alpha_term, x, m, eta, vectorised = vectorised_term)
  product_process(term)
}

n_rec <- function(data) NROW(data)

rows <- function(data, idx) {
  if (is.data.frame(data) || is.matrix(data)) {
    data[idx, , drop = FALSE]
  } else {
    data[idx]
  }
}

# Chunk boundaries: the last observation of each of several uneven chunks
random_ends <- function(t, seed) {
  set.seed(seed)
  sort(unique(c(sample(t, size = min(t, sample(3:7, 1))), t)))
}

# Everything read off a process (or test) after `t` observations
reading <- function(p, log) {
  out <- list(
    t = n_obs(p),
    last = value(p),
    path = value(p, Inf)
  )
  if (log) {
    out$log_last <- value(p, log = TRUE)
    out$log_path <- value(p, Inf, log = TRUE)
  }
  out
}

# Feed `data` to a fresh build() in chunks ending at `ends`, reading after
# every chunk, and compare each reading with the start of `whole`, the
# reading after all the data were fed at once. Every reading is compared, but
# they are reported as one expectation for each way of chunking, which keeps
# the file quick to run.
expect_same_in_chunks <- function(build, data, ends, whole, log, label) {
  p <- build()
  from <- 1L
  problems <- character(0)
  differs <- function(what, now, expected, end) {
    same <- all.equal(now, expected)
    if (!isTRUE(same)) {
      problems[length(problems) + 1L] <<- sprintf(
        "%s after observation %d: %s", what, end, paste(same, collapse = "; ")
      )
    }
  }
  for (end in ends) {
    update(p, new_x = rows(data, from:end))
    from <- end + 1L
    now <- reading(p, log)
    differs("n_obs", now$t, end, end)
    differs("path", now$path, whole$path[seq_len(end)], end)
    differs("value", now$last, whole$path[end], end)
    if (log) {
      differs("log path", now$log_path, whole$log_path[seq_len(end)], end)
      differs("log value", now$log_last, whole$log_path[end], end)
    }
  }
  expect_identical(problems, character(0), info = label)
  invisible(p)
}

# The property: all at once, one observation at a time, and in several random
# uneven chunks all give the same path at every prefix.
expect_incremental <- function(build, data, log = FALSE, seeds = 1:3) {
  t <- n_rec(data)
  all_at_once <- build()
  update(all_at_once, new_x = data)
  whole <- reading(all_at_once, log)
  expect_equal(whole$t, t)
  expect_length(whole$path, t)

  expect_same_in_chunks(build, data, seq_len(t), whole, log, "one at a time")
  for (seed in seeds) {
    expect_same_in_chunks(
      build, data, random_ends(t, seed), whole, log,
      sprintf("chunks (seed %d)", seed)
    )
  }
  invisible(whole)
}

set.seed(20261213)
scores <- sample(rep(c(1, 0), c(110, 90)))[1:60]
reals <- round(runif(40, 0.5, 2), 3)
votes <- sample(1:3, 80, replace = TRUE, prob = c(5, 3, 2))

# --- Every kind of composite ---------------------------------------------------

test_that("lag() extends, for one step and for several", {
  expect_incremental(\() lag(observations()), reals)
  expect_incremental(\() lag(running_sum(observations()), k = 2), reals)
  expect_incremental(\() lag(observations(), k = 5), reals)
  # More steps behind than there are observations
  expect_incremental(\() lag(running_sum(observations()), k = 100), reals[1:6])
  expect_incremental(\() lag(lag(observations()), k = 2), reals)
})

test_that("the first values of lag() keep their type", {
  one <- lag(observations(), k = 2)
  update(one, new_x = 1)
  update(one, new_x = 2)
  whole <- lag(observations(), k = 2)
  update(whole, new_x = c(1, 2))
  expect_identical(value(one, Inf), value(whole, Inf))
})

test_that("lag() of a process that is fed data starts from its first value", {
  expect_incremental(\() lag(counter()), reals)
  expect_incremental(\() lag(running_mean()), reals)
  expect_incremental(\() lag(running_variance(), k = 2), reals)
  expect_incremental(
    \() lag(remaining_mean(pop_size = 100, pop_mean = 1)), reals
  )

  seen <- lag(counter())
  update(seen, new_x = 1:3)
  expect_equal(value(seen, Inf), c(0, 1, 2))
})

test_that("running() with a function of the user's extends", {
  expect_incremental(
    \() running(observations(), \(mean, x) 0.9 * mean + 0.1 * x, start = 0.5),
    reals
  )
  expect_incremental(
    \() running(lag(observations()), \(most, x) max(most, x, na.rm = TRUE),
                start = -Inf),
    reals
  )
})

test_that("the summaries of a process extend", {
  doubled <- \() combine(\(x) 2 * x, observations())
  expect_incremental(\() running_sum(doubled()), reals)
  expect_incremental(\() running_sum(observations()), reals)
  expect_incremental(\() running_mean(doubled()), reals)
  expect_incremental(\() running_variance(doubled()), reals)
  expect_incremental(
    \() remaining_mean(doubled(), pop_size = 50, pop_mean = 2.4), reals
  )
  # The whole population, where nothing is left
  expect_incremental(
    \() remaining_mean(doubled(), pop_size = 40, pop_mean = 2.4), reals
  )
  expect_incremental(\() counter(doubled()), reals)
  expect_incremental(\() running_sum(combine(\(x) x > 1, observations())),
                     reals)
})

test_that("summaries keep the type they have when fed all at once", {
  whole <- running_sum(observations())
  update(whole, new_x = 1:6)
  pieces <- running_sum(observations())
  update(pieces, new_x = 1:2)
  value(pieces)
  update(pieces, new_x = 3:6)
  expect_identical(value(pieces, Inf), value(whole, Inf))

  seen <- counter(observations())
  update(seen, new_x = 1)
  update(seen, new_x = 5:6)
  expect_identical(value(seen, Inf), 1:3)
})

test_that("combine() extends, observation by observation and vectorised", {
  both <- function(vectorised) {
    \() {
      x <- observations()
      combine(\(x, s) x + s / 2, x, lag(running_sum(x)),
              vectorised = vectorised)
    }
  }
  expect_incremental(both(FALSE), reals)
  expect_incremental(both(TRUE), reals)
  # Named processes are passed by name
  expect_incremental(
    \() {
      x <- observations()
      combine(\(first, second) first - second,
              second = running_sum(x), first = x)
    },
    reals
  )
  # Values that are not numbers
  expect_incremental(
    \() combine(\(x) if (x > 1) "high" else "low", observations()), reals
  )
})

test_that("product_process() of a factor process extends", {
  bet <- \() {
    x <- observations()
    guess <- combine(\(s, t) (s + 1) / (t + 2), running_sum(x), counter(x))
    product_process(combine(
      \(x, p) ifelse(x == 1, p, 1 - p) / 0.5, x, lag(guess)
    ))
  }
  expect_incremental(bet, scores, log = TRUE)

  # Zero and infinite factors: the first infinite value is absorbing
  expect_incremental(
    \() product_process(observations()),
    c(2, 0.5, 3, 0, 4, Inf, 0, 2), log = TRUE
  )
  expect_incremental(
    \() product_process(observations()),
    c(2, Inf, 0, 0.5, 3), log = TRUE
  )
})

test_that("a batched process extends, with a function and with batches", {
  recoded <- \() combine(\(v) as.numeric(v == 1), observations())
  expect_incremental(
    \() product_process(batched(recoded(), \(x) ifelse(x == 1, 1.2, 0.9))),
    votes, log = TRUE
  )
  ten <- batch(
    \(x) dbinom(sum(x), 7, 0.5) / dbinom(sum(x), 7, 1 / 3), size = 7
  )
  expect_incremental(
    \() product_process(batched(recoded(), ten)), votes, log = TRUE
  )
  expect_incremental(\() product_process(ten), as.numeric(votes == 1),
                     log = TRUE)
})

test_that("stopped() extends, whatever the rule", {
  walk <- \() product_process(\(x) ifelse(x == 1, 1.3, 0.8))
  derived <- \() product_process(combine(\(x) ifelse(x == 1, 1.3, 0.8),
                                         observations()))
  rises <- stopping_rule(
    \(path) length(path) >= 3 && all(diff(tail(path, 3)) > 0),
    label = "two rises"
  )
  rules <- list(
    above(2), below(0.7), above(log(2), log = TRUE), after(17),
    above(2) | after(25), above(1.5) & below(1.2), above(1e6), rises,
    rises | above(3), after(10) & above(1.2)
  )
  for (rule in rules) {
    for (inner in list(walk, derived)) {
      expect_incremental(
        \() stopped(inner(), stopping_time = rule), scores, log = TRUE
      )
    }
  }
})

test_that("a stopped process reports its stopping time as data arrive", {
  build <- \() stopped(
    product_process(combine(\(x) ifelse(x == 1, 1.3, 0.8), observations())),
    stopping_time = above(2)
  )
  whole <- build()
  update(whole, new_x = scores)
  time <- stopping_time(whole)
  expect_false(is.na(time))

  one <- build()
  for (i in seq_along(scores)) {
    update(one, new_x = scores[i])
    expect_identical(stopping_time(one), if (i >= time) time else NA_integer_)
  }
})

test_that("min_process() and mean_process() extend", {
  parts <- \() {
    x <- observations()
    list(
      product_process(combine(\(x) ifelse(x == 1, 1.3, 0.8), x)),
      product_process(batched(x, \(x) ifelse(x == 1, 1.1, 0.95))),
      product_process(combine(\(x) ifelse(x == 1, 1.6, 0.5), x))
    )
  }
  expect_incremental(\() min_process(parts()), scores, log = TRUE)
  expect_incremental(\() mean_process(parts()), scores, log = TRUE)
  expect_incremental(
    \() mean_process(parts(), weights = c(0.3, 0, 0.7)), scores, log = TRUE
  )
  expect_incremental(
    \() mean_process(min_process(parts()), mean_process(parts()[1:2])),
    scores, log = TRUE
  )
})

# --- Nested constructions ------------------------------------------------------

test_that("ALPHA extends, with per-observation and vectorised combine()", {
  for (vectorised in c(FALSE, TRUE)) {
    expect_incremental(
      \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                    vectorised_eta = vectorised, vectorised_term = vectorised),
      scores, log = TRUE
    )
  }
})

test_that("a vectorised combine() in the middle of a graph extends", {
  # The estimate is vectorised, the term made from it is not
  expect_incremental(
    \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                  vectorised_eta = TRUE, vectorised_term = FALSE),
    scores, log = TRUE
  )
  expect_incremental(
    \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                  vectorised_eta = FALSE, vectorised_term = TRUE),
    scores, log = TRUE
  )
  # A mixture of two martingales over a vectorised recoding of the data
  expect_incremental(
    \() {
      x <- combine(\(v) as.numeric(v == 1), observations(), vectorised = TRUE)
      mean_process(
        inc_alpha(x, eta0 = 0.56, N = 200,
                  vectorised_eta = FALSE, vectorised_term = FALSE),
        inc_alpha(x, eta0 = 0.7, N = 200,
                  vectorised_eta = TRUE, vectorised_term = FALSE),
        weights = c(0.25, 0.75)
      )
    },
    ifelse(scores == 1, 1L, 2L), log = TRUE
  )
})

test_that("a plurality audit extends: the minimum of stopped products", {
  audit <- \() {
    ballots <- observations()
    tau <- above(1.5)
    against <- function(loser) {
      score <- combine(
        \(v) if (v == 1) 1 else if (v == loser) 0 else 1 / 2, ballots
      )
      stopped(
        inc_alpha(score, eta0 = 0.6, N = 400,
                  vectorised_eta = FALSE, vectorised_term = FALSE),
        stopping_time = tau
      )
    }
    sequential_test(min_process(against(2), against(3)), reject = tau)
  }
  expect_incremental(audit, votes, log = TRUE)

  whole <- audit()
  update(whole, new_x = votes)
  time <- stopping_time(whole)
  expect_false(is.na(time))
  expect_lt(time, length(votes))

  one <- audit()
  for (i in seq_along(votes)) {
    update(one, new_x = votes[i])
    expect_identical(stopping_time(one), if (i >= time) time else NA_integer_)
    expect_identical(
      decision(one), if (i >= time) "reject_H0" else "continue"
    )
  }
})

test_that("a batched product of a combination extends", {
  build <- \() {
    ballots <- observations()
    for_1 <- combine(\(v) as.numeric(v == 1), ballots)
    product_process(batched(
      for_1,
      \(x) dbinom(sum(x), 6, 0.5) / dbinom(sum(x), 6, 1 / 3), size = 6
    ))
  }
  expect_incremental(build, votes, log = TRUE)

  # The batch log too
  whole <- build()
  update(whole, new_x = votes)
  one <- build()
  for (v in votes) {
    update(one, new_x = v)
    value(one)
  }
  expect_equal(batches(one), batches(whole))
  expect_equal(n_pending(one), n_pending(whole))
})

test_that("rows of a table are combined as they arrive", {
  set.seed(4)
  ballots <- data.frame(
    first = sample(c("a", "b", "c"), 30, replace = TRUE),
    weight = round(runif(30), 2)
  )
  build <- \() {
    rows <- observations()
    score <- combine(\(row) if (row$first == "a") row$weight else 0, rows)
    combine(\(score, total) score + total / 10, score, running_sum(score))
  }
  expect_incremental(build, ballots)

  # A matrix, and the observations themselves
  tallies <- matrix(as.numeric(sample(0:3, 60, replace = TRUE)), ncol = 2)
  expect_incremental(
    \() running_mean(combine(\(row) sum(row), observations())), tallies
  )
  whole <- observations()
  update(whole, new_x = ballots)
  one <- observations()
  for (i in seq_len(nrow(ballots))) {
    update(one, new_x = ballots[i, , drop = FALSE])
  }
  expect_equal(value(one, Inf), value(whole, Inf))
  expect_equal(value(one), value(whole))
})

# --- When the values are read ---------------------------------------------------

test_that("reading between updates changes nothing", {
  builds <- list(
    \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                  vectorised_eta = FALSE, vectorised_term = FALSE),
    \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                  vectorised_eta = TRUE, vectorised_term = FALSE),
    \() {
      x <- observations()
      min_process(
        stopped(product_process(combine(\(x) ifelse(x == 1, 1.3, 0.8), x)),
                stopping_time = above(2)),
        product_process(lag(running(x, \(s, x) 0.5 * s + x, start = 1)))
      )
    }
  )
  for (build in builds) {
    read <- build()
    unread <- build()
    from <- 1L
    for (end in random_ends(length(scores), seed = 9)) {
      update(read, new_x = scores[from:end])
      update(unread, new_x = scores[from:end])
      value(read)
      value(read, Inf)
      from <- end + 1L
    }
    # Equal, not identical: a running total continued from where it stood
    # can differ in the last bit from one summed in a single pass
    expect_equal(value(unread, Inf), value(read, Inf))
    expect_equal(value(unread), value(read))
    expect_equal(
      value(unread, Inf, log = TRUE), value(read, Inf, log = TRUE)
    )
  }
})

test_that("the last few values are those at the end of the path", {
  x <- observations()
  total <- running_sum(x)
  update(total, new_x = 1:3)
  update(total, new_x = 4:6)
  expect_equal(value(total, 2), c(15, 21))
  expect_equal(value(total, 6), value(total, Inf))
  expect_equal(value(total, 60), value(total, Inf))
  expect_equal(value(lag(total), 3), c(6, 10, 15))
})

# --- Functions that look ahead -------------------------------------------------

test_that("a vectorised function that rewrites the past is recomputed", {
  builds <- list(
    # Every value changes with every observation
    \() {
      x <- observations()
      turned <- combine(rev, x, vectorised = TRUE)
      list(
        turned,
        lag(turned),
        running_sum(turned),
        running(turned, \(s, v) 0.5 * s + v, start = 0),
        combine(\(a, b) a - b, turned, x),
        product_process(combine(\(v) 1 + v / 10, turned)),
        stopped(product_process(combine(\(v) 1 + v / 10, turned)),
                stopping_time = above(4)),
        min_process(turned, lag(running_mean(turned))),
        mean_process(turned, x)
      )
    },
    # The past changes only now and then: when a new maximum arrives
    \() {
      x <- observations()
      below_max <- combine(\(x) x - max(x), x, vectorised = TRUE)
      list(
        below_max,
        running_variance(below_max),
        lag(running_mean(below_max), k = 2),
        product_process(combine(\(v) exp(v), below_max)),
        combine(\(a, b) a + b, running_sum(below_max), counter(below_max),
                vectorised = TRUE)
      )
    }
  )
  for (build in builds) {
    for (ends in list(seq_along(reals), random_ends(length(reals), seed = 5))) {
      pieces <- build()
      from <- 1L
      for (end in ends) {
        update(pieces[[1L]], new_x = reals[from:end])
        from <- end + 1L
        afresh <- build()
        update(afresh[[1L]], new_x = reals[seq_len(end)])
        for (i in seq_along(pieces)) {
          where <- sprintf("process %d after observation %d", i, end)
          expect_equal(
            value(pieces[[i]], Inf), value(afresh[[i]], Inf), info = where
          )
          expect_equal(value(pieces[[i]]), value(afresh[[i]]), info = where)
        }
      }
    }
  }
})

test_that("a vectorised function is always given whole paths", {
  seen <- integer(0)
  x <- observations()
  summed <- combine(
    \(x) {
      seen <<- c(seen, length(x))
      cumsum(x)
    },
    x, vectorised = TRUE
  )
  calls <- 0L
  after <- combine(
    \(s) {
      calls <<- calls + 1L
      s + 1
    },
    summed
  )
  for (i in 1:6) {
    update(after, new_x = i)
    expect_equal(value(after), sum(1:i) + 1)
  }
  # The whole path each time, not the new observation alone
  expect_identical(seen[seen > 1L], 2:6)
  # Its earlier values did not change, so what follows it was only extended
  expect_identical(calls, 6L)
})

# --- Resets --------------------------------------------------------------------

test_that("after a reset the path is that of a fresh process", {
  builds <- list(
    \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                  vectorised_eta = FALSE, vectorised_term = FALSE),
    \() inc_alpha(observations(), eta0 = 0.56, N = 200,
                  vectorised_eta = TRUE, vectorised_term = TRUE),
    \() lag(running(observations(), \(s, x) 0.5 * s + x, start = 1), k = 2),
    \() running_variance(combine(\(x) 3 * x, observations())),
    \() {
      x <- observations()
      mean_process(
        stopped(product_process(combine(\(x) ifelse(x == 1, 1.3, 0.8), x)),
                stopping_time = above(2)),
        product_process(batched(x, \(x) ifelse(x == 1, 1.2, 0.9)))
      )
    }
  )
  later <- rev(scores)[1:25]
  for (build in builds) {
    p <- build()
    update(p, new_x = scores[1:20])
    value(p)
    update(p, new_x = scores[21:40])
    value(p, Inf)
    reset(p)
    expect_equal(n_obs(p), 0)
    expect_length(value(p, Inf), 0)
    update(p, new_x = later[1:10])
    value(p)
    update(p, new_x = later[11:25])

    fresh <- build()
    update(fresh, new_x = later)
    expect_equal(value(p, Inf), value(fresh, Inf))
    expect_equal(value(p), value(fresh))

    # Reset and fed again without a read in between
    reset(p)
    update(p, new_x = later)
    expect_equal(value(p, Inf), value(fresh, Inf))
  }
})

test_that("resetting something else does not disturb a path", {
  p <- inc_alpha(observations(), eta0 = 0.56, N = 200,
                 vectorised_eta = FALSE, vectorised_term = FALSE)
  whole <- inc_alpha(observations(), eta0 = 0.56, N = 200,
                     vectorised_eta = FALSE, vectorised_term = FALSE)
  update(whole, new_x = scores)
  other <- running_sum(observations())

  update(p, new_x = scores[1:30])
  value(p)
  update(other, new_x = 1:3)
  reset(other)
  update(p, new_x = scores[31:60])
  expect_equal(value(p, Inf), value(whole, Inf))
  expect_equal(value(other, Inf), numeric(0))
})

# --- Shared processes ----------------------------------------------------------

test_that("processes sharing their observations and a summary stay correct", {
  build <- \() {
    x <- observations()
    shared <- running_sum(x)
    list(
      x = x,
      a = combine(\(s, x) s - x, shared, x),
      b = lag(shared, k = 2),
      c = product_process(combine(\(s, t) 1 + s / (10 * t), shared,
                                  counter(x)))
    )
  }
  whole <- build()
  update(whole$x, new_x = reals)

  parts <- build()
  from <- 1L
  step <- 0L
  for (end in c(1, 2, 5, 6, 13, 14, 15, 27, 40)) {
    step <- step + 1L
    # Fed through a different process each time, and read in a different
    # order, with some processes not read at all until later
    feed <- parts[[c("x", "a", "b", "c")[step %% 4L + 1L]]]
    update(feed, new_x = reals[from:end])
    from <- end + 1L
    for (name in list(c("a", "b"), "c", c("b", "c", "a"), "b")[[step %% 4L + 1L]]) {
      expect_equal(
        value(parts[[name]], Inf), value(whole[[name]], Inf)[seq_len(end)],
        info = sprintf("%s after observation %d", name, end)
      )
    }
  }
  for (name in c("a", "b", "c")) {
    expect_equal(value(parts[[name]], Inf), value(whole[[name]], Inf))
    expect_equal(n_obs(parts[[name]]), length(reals))
  }
})

# --- How often a function is called --------------------------------------------

test_that("a per-observation function is called once for each observation", {
  calls <- 0L
  x <- observations()
  doubled <- combine(
    \(x) {
      calls <<- calls + 1L
      2 * x
    },
    x
  )
  total <- running_sum(doubled)
  for (i in 1:25) {
    update(total, new_x = i)
    expect_equal(value(total), i * (i + 1))
    expect_equal(value(doubled), 2 * i)
    value(doubled, Inf)
  }
  expect_identical(calls, 25L)

  # In chunks too, and however often the values are read
  update(total, new_x = 26:40)
  value(total)
  value(doubled, Inf)
  print(total) |> capture.output()
  expect_identical(calls, 40L)
})

test_that("the function of running() is called once for each observation", {
  calls <- 0L
  x <- observations()
  smoothed <- running(
    x,
    \(mean, x) {
      calls <<- calls + 1L
      0.9 * mean + 0.1 * x
    },
    start = 0
  )
  for (i in 1:12) {
    update(smoothed, new_x = i)
    value(smoothed)
  }
  expect_identical(calls, 12L)
})

# --- Errors part-way -----------------------------------------------------------

test_that("an error in a function leaves the process as it was", {
  x <- observations()
  fussy <- combine(\(x) if (x < 0) stop("bad value") else x, x)
  total <- running_sum(fussy)
  ep <- product_process(combine(\(x) 1 + x, fussy))

  update(x, new_x = c(1, 2))
  expect_equal(value(total, Inf), c(1, 3))
  expect_equal(value(ep, Inf), c(2, 6))

  # The second of three new observations fails
  update(x, new_x = c(3, -1, 5))
  for (again in 1:2) {
    expect_error(value(fussy), "bad value")
    expect_error(value(fussy, Inf), "bad value")
    expect_error(value(total), "bad value")
    expect_error(value(total, Inf), "bad value")
    expect_error(value(ep), "bad value")
    expect_error(value(ep, Inf, log = TRUE), "bad value")
  }
  # More data do not hide it
  update(x, new_x = 4)
  expect_error(value(total, Inf), "bad value")
  expect_equal(n_obs(total), 6)
  expect_equal(value(x, Inf), c(1, 2, 3, -1, 5, 4))

  reset(x)
  update(x, new_x = c(1, 2, 3))
  expect_equal(value(total, Inf), c(1, 3, 6))
  expect_equal(value(ep, Inf), c(2, 6, 24))
})

test_that("an error in running() or in a factor leaves the process as it was", {
  x <- observations()
  picky <- running(
    x, \(s, x) if (x > 10) stop("too big") else s + x, start = 0
  )
  update(picky, new_x = c(1, 2))
  expect_equal(value(picky), 3)
  update(picky, new_x = c(3, 11, 4))
  expect_error(value(picky), "too big")
  expect_error(value(picky, Inf), "too big")

  y <- observations()
  ep <- product_process(y)
  update(ep, new_x = c(2, 3))
  expect_equal(value(ep), 6)
  update(ep, new_x = c(2, -1, 2))
  expect_error(value(ep), "non-negative")
  expect_error(value(ep, Inf), "non-negative")
  expect_error(value(ep, log = TRUE), "non-negative")

  # A summary given something it cannot take
  z <- observations()
  total <- running_sum(z)
  update(total, new_x = c(1, 2))
  expect_equal(value(total), 3)
  update(total, new_x = c(NA, 4))
  expect_error(value(total), "missing values")
  expect_error(value(total, Inf), "missing values")
})

test_that("a vectorised function that fails does not leave a stale path", {
  x <- observations()
  limited <- combine(
    \(x) if (length(x) > 3) stop("too long") else x, x, vectorised = TRUE
  )
  after <- lag(limited)
  update(after, new_x = 1:3)
  expect_equal(value(after, Inf), c(NA, 1, 2))
  update(after, new_x = 4)
  expect_error(value(after), "too long")
  expect_error(value(after, Inf), "too long")
  expect_error(value(limited, Inf), "too long")
})

# --- Long paths ----------------------------------------------------------------

test_that("many single observations give the path of one long update", {
  set.seed(8)
  draws <- sample(rep(c(1, 0), c(1100, 900)))[1:1200]
  build <- \() inc_alpha(observations(), eta0 = 0.56, N = 2000,
                         vectorised_eta = FALSE, vectorised_term = FALSE)
  whole <- build()
  update(whole, new_x = draws)
  one <- build()
  for (draw in draws) {
    update(one, new_x = draw)
    value(one)
  }
  expect_equal(value(one, Inf), value(whole, Inf))
  expect_equal(value(one, Inf, log = TRUE), value(whole, Inf, log = TRUE))
})

# --- Batched processes downstream of a function that rewrites the past ---------

test_that("a batched process starts again when the past of its input changes", {
  build <- \() {
    x <- observations()
    # Not causal: every value depends on all the data so far
    centred <- combine(\(x) x - mean(x), x, vectorised = TRUE)
    b <- batched(centred, \(v) exp(sum(v)), size = 3)
    list(x = x, b = b, m = product_process(b))
  }
  set.seed(31)
  data <- round(rnorm(40), 2)
  chunks <- split(data, rep(1:8, c(1, 4, 2, 9, 5, 3, 10, 6)))

  live <- build()
  seen <- numeric(0)
  for (chunk in chunks) {
    update(live$x, new_x = chunk)
    seen <- c(seen, chunk)
    fresh <- build()
    update(fresh$x, new_x = seen)
    expect_equal(value(live$b, Inf), value(fresh$b, Inf))
    expect_equal(value(live$m, Inf), value(fresh$m, Inf))
    expect_equal(batches(live$b), batches(fresh$b))
    expect_identical(n_pending(live$b), n_pending(fresh$b))
  }
})

test_that("a batched process scores each observation once", {
  calls <- 0L
  x <- observations()
  scores <- combine(\(x) x / 2, x)
  b <- batched(scores, \(v) { calls <<- calls + length(v); 1 + v })
  m <- product_process(b)
  for (i in 1:30) {
    update(m, new_x = i / 30)
    value(m)
  }
  expect_identical(calls, 30L)
  expect_equal(value(m, Inf), cumprod(1 + (1:30) / 60))
})
