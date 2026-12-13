# Build processes from other processes

Operations for making a process out of others. Together with the running
summaries
([`running_sum()`](https://fleverest.github.io/seqan/reference/running_summaries.md),
[`running_mean()`](https://fleverest.github.io/seqan/reference/running_summaries.md),
[`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md),
[`counter()`](https://fleverest.github.io/seqan/reference/counter.md))
and
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md),
they are enough to write most sequential tests as a short formula.

- `observations()`: the data themselves, as a process. Its value after
  each observation is that observation, \\X_t\\.

- [`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md):
  a process as it stood *before* each observation. Its first value is
  the starting value of the process it is given, and from then on it is
  one observation behind. `B <- lag(A)` is \$\$B_t = A\_{t-1}\$\$

- `combine()`: a function of the values of several processes at the same
  moment, observation by observation. `C <- combine(f, A, B)` is \$\$C_t
  = f(A_t, B_t)\$\$

- `running()`: a running summary you define, by saying how the summary
  changes with each new value. `B <- running(A, f, start = b)` is
  \$\$B_0 = b, \quad B_t = f(B\_{t-1}, A_t)\$\$

- `min_process()` and `mean_process()`: the minimum, or a mean with
  fixed weights, of several processes after each observation. They are
  `combine()` for the two cases that matter most for tests.
  `C <- min_process(A, B)` and `C <- mean_process(A, B, weights = w)`
  are \$\$C_t = \min\\A_t, B_t\\\$\$ \$\$C_t = w_1 A_t + w_2 B_t\$\$

## Usage

``` r
observations(stream = NULL)

combine(f, ..., vectorised = FALSE)

running(x, f, start)

min_process(...)

mean_process(..., weights = NULL)
```

## Arguments

- stream:

  Optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from; `NULL` to feed data directly with
  `update(process, new_x = data)`

- f:

  For `combine()`, a function of one value from each process (or of
  their whole paths, with `vectorised = TRUE`). For `running()`, a
  function of the summary so far and the new value, returning the new
  summary.

- ...:

  The processes to combine, or a single list of them. At least two for
  `min_process()` and `mean_process()`.

- vectorised:

  Whether `f` takes whole paths and returns one value per observation.

- x:

  A [process](https://fleverest.github.io/seqan/reference/process.md).

- start:

  The value of the summary before any data.

- weights:

  For `mean_process()`, one non-negative weight per process, summing
  to 1. Equal weights by default.

## Value

A [process](https://fleverest.github.io/seqan/reference/process.md).

## Details

A process built this way receives no data of its own. Its values are
worked out, when asked for, from the processes it was built from, and so
on down to the processes that receive data, normally a single
`observations()`. Values already worked out are kept, and when more data
arrive only the values for the new observations are added.
[`update()`](https://fleverest.github.io/seqan/reference/update.process.md)
on any process passes the new data to the processes underneath that
receive data, each of which gets it once.

[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md) is
what makes a quantity usable in a test. A bet on the next observation
may depend on anything seen before it, but not on the observation
itself: `lag(running_mean(x))` is the mean of the observations *before*
the current one, and so is a fair thing to base that bet on.

By default `combine()` calls `f` once per observation, with one value
from each process, so any function of single values works:
`combine(min, a, b)` is the smaller of `a` and `b` at each observation.
With `vectorised = TRUE`, `f` is called once with the whole paths and
must return one value per observation. That is much faster when a lot of
data arrive at once, but needs a vectorised function (`pmin`, not
`min`), and `f` is called again on the whole paths each time more data
arrive.

The processes given to `combine()` are passed to `f` in order, or by
name if they are named.

## Minimum and mean of e-processes

The main use of `min_process()` and `mean_process()` is combining
e-processes for several null hypotheses:

- **`min_process()`, for intersection-union tests.** If each component
  is an e-process for its own null hypothesis, the minimum is an
  e-process for the *union* of those nulls: whichever null is true, the
  minimum is no larger than that null's e-process. Rejecting when the
  minimum reaches `1 / alpha` is a level `alpha` test that rejects only
  when every component null is rejected.

- **`mean_process()`, for union-intersection tests.** If every component
  is an e-process under the *intersection* of the nulls (all of them
  true at once), so is their mean with fixed weights. Rejecting when it
  reaches `1 / alpha` is a level `alpha` test of the intersection, which
  can reject on the strength of a single component.

As elsewhere, seqan only does the arithmetic: whether the result is an
e-process depends on whether the components are.

For an intersection-union test, take the minimum of the *stopped*
e-processes, each frozen when it first reaches `1 / alpha`:

    tau <- above(1 / alpha)
    min_process(
      stopped(ep1, stopping_time = tau),
      stopped(ep2, stopping_time = tau)
    )

The plain minimum reaches `1 / alpha` only if every component is above
it at the same moment. The minimum of the stopped processes reaches it
once every component has been above it at some point, which happens at
least as often, and it is still an e-process because a stopped e-process
is one.

The weights of `mean_process()` must be fixed in advance. Choosing them
from the data seen so far is not valid: weights that follow whichever
component is currently largest would give the running maximum, which is
not an e-process. Weights that adapt are a different construction, in
which the wealth is rebalanced between the components before each
observation. That is valid only when every component is a product of
e-variables, not for e-processes in general, and seqan does not offer it
yet.

The components share one clock.
[`update()`](https://fleverest.github.io/seqan/reference/update.process.md)
on the combined process passes the same data to every process
underneath, each of which receives it once, even if it appears in
several components. Each component must have seen the same number of
observations whenever a value is asked for, so do not update some
components on their own.

[`value()`](https://fleverest.github.io/seqan/reference/value.md) of
either accepts `log = TRUE`.

## Examples

``` r
x <- observations()
total <- running_sum(x)
before <- lag(total)
both <- combine(\(x, before) x + before, x, before)

update(both, new_x = c(1, 0, 1, 1))

value(x, Inf)       # the data
#> [1] 1 0 1 1
value(total, Inf)   # the sum so far
#> [1] 1 1 2 3
value(before, Inf)  # the sum before each observation
#> [1] 0 1 1 2
value(both, Inf)    # the two added together: the sum again
#> [1] 1 1 2 3

# A running summary of your own: an exponentially weighted mean
recent <- running(x, \(mean, x) 0.9 * mean + 0.1 * x, start = 0.5)
value(recent, Inf)
#> [1] 0.55000 0.49500 0.54550 0.59095

# The value before any data comes from the starting values
reset(both)
value(before)
#> [1] 0
value(recent)
#> [1] 0.5

# Two e-processes for two nulls about the same coin flips.
# H0a: p = 0.5 and H0b: p = 0.55, each against p = 0.7.
against <- function(p0) {
  function(x) ifelse(x == 1, 0.7 / p0, 0.3 / (1 - p0))
}
ep_a <- product_process(against(0.5))
ep_b <- product_process(against(0.55))

# Intersection-union test: reject "p is 0.5 or 0.55" at level 0.05
tau <- above(1 / 0.05)
both <- min_process(
  stopped(ep_a, stopping_time = tau),
  stopped(ep_b, stopping_time = tau)
)
iut <- sequential_test(both, reject = tau)

set.seed(1)
update(iut, new_x = rbinom(300, 1, 0.7))
stopping_time(tau, ep_a)
#> [1] 32
stopping_time(tau, ep_b)
#> [1] 59
stopping_time(iut)  # once both have been reached
#> [1] 59

# Averaging two bets against the single null p = 0.5
bold <- product_process(function(x) ifelse(x == 1, 1.8, 0.2))
timid <- product_process(function(x) ifelse(x == 1, 1.2, 0.8))
hedged <- mean_process(bold, timid, weights = c(0.25, 0.75))
update(hedged, new_x = rbinom(50, 1, 0.7))
value(hedged)
#> [1] 10.39193
```
