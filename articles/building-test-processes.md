# Building test processes from other processes

Most sequential tests are assembled from the same few parts. Some
summaries of the data are kept up to date. A bet on the next observation
is made from where those summaries stood *before* it. The bets are
multiplied together, and the test rejects when the product gets large.

seqan lets you write a test that way: as a handful of processes, each
built from the ones before it. This vignette introduces the building
blocks, then uses them twice:

1.  to build the ALPHA martingale, a test for the mean of a finite
    population sampled without replacement, and
2.  to build a risk-limiting audit of a three-candidate plurality
    election out of two ALPHA martingales.

In both cases a diagram of the processes is shown next to the code, and
the two have the same shape.

[`vignette("notation")`](https://fleverest.github.io/seqan/articles/notation.md)
sets out the mathematics each function stands for.

## The building blocks

A *process* has a value after each observation. The simplest one is the
data themselves:

``` r

x <- observations()
```

Everything else is made from other processes. There are four ways to do
it.

**Running summaries** accumulate a process over time.
[`running_sum()`](https://fleverest.github.io/seqan/reference/running_summaries.md),
[`running_mean()`](https://fleverest.github.io/seqan/reference/running_summaries.md),
[`running_variance()`](https://fleverest.github.io/seqan/reference/running_summaries.md),
[`counter()`](https://fleverest.github.io/seqan/reference/counter.md)
and
[`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md)
are provided, and
[`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
makes one from a function of your own.

``` r

total <- running_sum(x)
```

**[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)**
is a process as it stood before each observation. Its first value is the
other process’s starting value, and from then on it is one observation
behind.

``` r

before <- lag(total)
```

**[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)**
applies a function to the values of several processes at the same
moment.

``` r

both <- combine(\(x, before) x + before, x, before)
```

**[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)**
multiplies the values of a process together as it goes. It is used
below.

None of these has done anything yet: they describe how values will be
worked out once there are data.
[`update()`](https://fleverest.github.io/seqan/reference/update.process.md)
supplies the data. It can be called on any of them, and passes the data
down to the
[`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
they were built from.

``` r

update(both, new_x = c(1, 0, 1, 1))

value(x, Inf)       # the data
#> [1] 1 0 1 1
value(total, Inf)   # the sum so far
#> [1] 1 1 2 3
value(before, Inf)  # the sum before each observation
#> [1] 0 1 1 2
value(both, Inf)    # the observation plus the earlier sum: the sum again
#> [1] 1 1 2 3
```

`value(p)` is the current value and `value(p, Inf)` is the whole path.

### Why `lag()` matters

A bet on the next observation may use anything seen before it, but not
the observation itself. A bet that peeks is not a fair bet, and a test
built on it has no guarantee.

[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md) is
how that rule is written down. `running_mean(x)` includes the current
observation; `lag(running_mean(x))` does not. When a quantity is used to
decide a bet, it should appear lagged.
[`predictable()`](https://fleverest.github.io/seqan/reference/predictable.md)
checks it: it is `TRUE` for a process built only from lagged ones.

## One ALPHA martingale

ALPHA tests whether the mean of a finite population is at most some
value $`\mu`$, by sampling from it without replacement.[^1] Here the
population has $`N`$ values between 0 and $`u`$, and the scores drawn
form a process $`A`$. In the code these are `mu` (default $`\tfrac12`$),
`N`, `u` and `x`.

Before each draw, three numbers are known:

- `x`, about to be drawn: $`A_t`$;
- `m`, the mean of the values *not yet drawn*, if the null were exactly
  true: $`m_{t-1}`$. It moves with every draw: a large value drawn
  leaves less for the rest.
- `eta`, a guess at the true mean of the values not yet drawn:
  $`\eta_{t-1}`$.

The subscript is $`t - 1`$ because both are worked out from the first
$`t - 1`$ draws. The bet pays

``` math
F_t = \frac{A_t}{m_{t-1}} \cdot \frac{\eta_{t-1} - m_{t-1}}{u - m_{t-1}}
  + \frac{u - \eta_{t-1}}{u - m_{t-1}}
```

which is expected to pay 1 or less if the null is true, for any `eta`
between `m` and `u`, and more than 1 if the truth is nearer `eta` than
`m`. The martingale $`M`$ is the running product of these payoffs:

``` math
M_0 = 1, \qquad M_t = \prod_{i \le t} F_i.
```

As processes, that looks like this:

![How one ALPHA martingale is built from
processes](figures/alpha-martingale.svg)

### The code

Four summaries of the scores are kept, and each is lagged, so that
before draw $`t`$ they describe the first $`t - 1`$ draws:

``` math
S_{t-1} = \sum_{i \le t-1} A_i, \qquad t - 1, \qquad V_{t-1}, \qquad
m_{t-1} = \frac{N \mu - S_{t-1}}{N - (t - 1)}.
```

These are the sum of the scores so far, how many there have been, their
variance, and the mean of the values not yet drawn if the population
mean were $`\mu`$.

The guess `eta` is a function of those four numbers. This one is Stark’s
“shrink-trunc” estimator, as implemented in
[SHANGRLA](https://github.com/pbstark/SHANGRLA). It takes the mean of
the scores so far, shrinks it towards a starting guess `eta0` as though
`d` earlier draws had come out at `eta0`, optionally shrinks that
towards $`u`$ with weight $`f / \sigma_{t-1}`$, and then truncates the
result to lie between $`m_{t-1}`$ and $`u`$, with a margin $`e_{t-1}`$
that narrows as draws accumulate:

``` math
\sigma_{t-1} = \max\{\sqrt{V_{t-1}}, \, \text{minsd}\} \text{ for } t \ge 3,
\text{ and } 1 \text{ otherwise}, \qquad e_{t-1} = \frac{c}{\sqrt{d + t - 1}}
```

\$\$\hat\eta\_{t-1} = \left. \left( \frac{d \\ \eta_0 + S\_{t-1}}{d +
t - 1} + \frac{f u}{\sigma\_{t-1}} \right) \middle/ \left( 1 +
\frac{f}{\sigma\_{t-1}} \right) \right.\$\$

``` math
\eta_{t-1} = \min\left\{\max\left\{\hat\eta_{t-1}, \; m_{t-1} + e_{t-1}\right\},
\; u - e_{t-1}\right\}
```

The truncation is not optional: a guess below $`m_{t-1}`$ would bet
against the alternative, and the test would lose its guarantee. With the
default $`f = 0`$ there is no shrinkage towards $`u`$, and the variance
plays no part.

``` r

shrink_trunc <- function(total, seen, var, m, eta0, mu = 1 / 2, u = 1,
                         c = (eta0 - mu) / 2 - .Machine$double.eps,
                         d = 100, f = 0, minsd = 1e-6) {
  eps <- .Machine$double.eps
  if (u - c < mu + c) c <- (u - c) / 2             # keep the bounds consistent
  sd  <- ifelse(seen < 2, 1, pmax(sqrt(var), minsd))
  eta <- ((d * eta0 + total) / (d + seen) + u * f / sd) / (1 + f / sd)  # shrink
  tol <- c / sqrt(d + seen)                        # the margin e
  pmin(pmax(eta, m * (1 + eps) + tol), u * (1 - eps) - tol)             # truncate
}
```

Then the payoff of one draw, as an ordinary function of three numbers.
This is $`F_t`$ above, with `x` $`= A_t`$, `m` $`= m_{t-1}`$ and `eta`
$`= \eta_{t-1}`$, except that it is 1 when $`m_{t-1} \ge u`$ (the null
is certain, so there is nothing to gain) and $`\infty`$ when
$`m_{t-1} < 0`$ (the null is impossible), and that $`A_t / m_{t-1}`$ is
taken to be 0 when $`A_t = 0`$, so that $`m_{t-1} = 0`$ does not give
$`0 / 0`$:

``` r

alpha_term <- function(x, m, eta, u = 1) {
  term <- ifelse(x == 0, 0, x / m) * (eta - m) / (u - m) + (u - eta) / (u - m)
  term[m >= u] <- 1    # the null is now certain: nothing to gain
  term[m < 0] <- Inf   # the null is now impossible
  term
}
```

Both are plain functions of numbers. The martingale is where they meet
the processes:

``` r

# H0: a population of N values in [0, u] has mean at most mu.
# `estim_mean` guesses the mean from the four lagged summaries; further
# arguments (such as eta0) are passed on to it.
alpha_mart <- function(x, N, mu = 1 / 2, u = 1, estim_mean = shrink_trunc,
                       ...) {
  total <- lag(running_sum(x))                                    # S_{t-1}
  seen  <- lag(counter(x))                                        # t - 1
  var   <- lag(running_variance(x))                               # V_{t-1}
  m     <- lag(remaining_mean(x, pop_size = N, pop_mean = mu))    # m_{t-1}

  eta <- combine(
    \(total, seen, var, m) {
      estim_mean(total, seen, var, m, mu = mu, u = u, ...)         # eta_{t-1}
    },
    total, seen, var, m, vectorised = TRUE
  )
  term <- combine(
    \(x, m, eta) alpha_term(x, m, eta, u = u),                    # F_t
    x, m, eta, vectorised = TRUE
  )
  product_process(term)                                           # M_t
}
```

`vectorised = TRUE` says the function works on whole vectors at once,
which arithmetic like this does. It is there for speed and changes
nothing else; there is more on it at the end.

### Reading the code against the diagram

Each line of `alpha_mart()` is one or two boxes.

| Code | Box | What it does |
|----|----|----|
| `x` | `x` | The scores $`A_t`$, one per draw. `alpha_mart()` is given this process; it does not care where the scores come from. |
| `running_sum(x)`, `counter(x)`, `running_variance(x)` | The same three boxes | The sum $`S_t`$, the number $`t`$ and the variance $`V_t`$ of the scores so far. |
| `remaining_mean(x, pop_size = N, pop_mean = mu)` | `remaining_mean(x)` | If the whole population had mean $`\mu`$, the mean of the part not yet drawn: $`m_t`$. |
| `total <- lag(...)`, `seen <- lag(...)`, `var <- lag(...)`, `m <- lag(...)` | The four [`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md) boxes | Each summary as it stood before the draw: $`S_{t-1}`$, $`t - 1`$, $`V_{t-1}`$ and $`m_{t-1}`$. $`m_{t-1}`$ is the null’s claim about the next draw. |
| `eta <- combine(estim_mean, ...)` | `eta <- combine(estim_mean, ...)` | The guess at the mean, from the four lagged summaries: $`\eta_{t-1}`$. |
| `combine(alpha_term, ...)` | `combine(alpha_term, ...)` | The payoff of each draw, from the score, $`m_{t-1}`$ and $`\eta_{t-1}`$: $`F_t`$. |
| `product_process(term)` | `product_process(...)` | The running product of the payoffs: $`M_t`$. |

The four
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)
calls are the row of grey boxes. Everything above them looks at the data
up to and including the current draw; everything below them, except `x`
itself, sees only the past.

### Trying it

A population of 1,000 scores with mean 0.56, tested against the null
that the mean is at most a half:

``` r

set.seed(11)
population <- sample(rep(c(1, 0), c(560, 440)))

mart <- alpha_mart(observations(), eta0 = 0.56, N = 1000)
test <- sequential_test(mart, reject = above(1 / 0.05))

update(test, new_x = population[1:500])
decision(test)
#> [1] "reject_H0"
stopping_time(test)
#> [1] 85
```

![The ALPHA martingale over 500 draws, on a log scale, crossing the
rejection threshold of
20.](building-test-processes_files/figure-html/unnamed-chunk-12-1.png)

### Swapping the guess

ALPHA is a family of tests, one for each way of guessing the mean. Any
function of the four lagged summaries will do as `estim_mean`, provided
what it returns lies between `m` and `u`. For a population of 0s and 1s,
the posterior mean under a Beta($`a`$, $`b`$) prior:

``` r

posterior_mean <- function(total, seen, var, m, a, b, u = 1, eps = 1e-6, ...) {
  eta <- (a + total) / (a + b + seen)
  pmin(pmax(eta, m + eps), u * (1 - eps))
}

with_prior <- alpha_mart(
  observations(), N = 1000, estim_mean = posterior_mean, a = 5, b = 4
)
update(with_prior, new_x = population[1:500])
stopping_time(above(1 / 0.05), with_prior)
#> [1] 86
```

A guess need not be a function of those four. Any lagged process will
do, as long as it is truncated in the same way. A mean that forgets,
built with
[`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
from the summary so far and the new value:

``` r

# Each new score gets weight w, the past gets the rest. `m` is the lagged
# remaining mean, as in alpha_mart().
weighted_recent <- function(x, m, eta0, w = 0.05, u = 1, eps = 1e-6) {
  recent <- lag(running(x, \(mean, x) (1 - w) * mean + w * x, start = eta0))
  combine(
    \(eta, m) pmin(pmax(eta, m + eps), u * (1 - eps)), recent, m,
    vectorised = TRUE
  )
}
```

To use it, build `eta` from it in `alpha_mart()` in place of the
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
of the four summaries. Nothing else needs to know.

## A plurality audit

An election has three candidates and candidate 1 is reported to have
won. An audit draws ballots at random and looks at them, and should end
with either strong evidence that candidate 1 really won, or a full hand
count.

Candidate 1 won if they beat candidate 2 *and* beat candidate 3. Each of
those can be turned into a statement about a mean, using an *assorter*:
score a ballot 1 if it is for the winner, 0 if it is for the loser, and
½ otherwise. The winner got more votes than the loser exactly when the
mean score over all ballots is above ½.[^2]

With $`w`$ the reported winner and $`l`$ a losing candidate, the
assorter is

``` math
a_l(x) = \begin{cases} 1 & x = w \\ 0 & x = l \\ \tfrac12 & \text{otherwise,} \end{cases}
```

and a ballot $`X_t`$ scores $`A^{(l)}_t = a_l(X_t)`$.

So there are two nulls, “candidate 2 actually tied or beat candidate 1”
and the same for candidate 3, each of the form “this mean is at most ½”,
and each testable with ALPHA. Write $`M^{(l)}`$ for the ALPHA martingale
of $`A^{(l)}`$, and $`\tau_l`$ for the first time it reaches
$`1/\alpha`$:

``` math
\tau_l = \min\{t : M^{(l)}_t \ge 1/\alpha\}.
```

The audit can stop once *both* have been rejected. It stops when the
smaller of the two martingales, each frozen at $`\tau_l`$, reaches
$`1/\alpha`$:

``` math
M_t = \min_l M^{(l)}_{t \wedge \tau_l}, \qquad
\tau = \min\{t : M_t \ge 1/\alpha\}.
```

![How a plurality audit is built from two ALPHA
martingales](figures/plurality-audit.svg)

### The code

Built in the open first, so that each piece can be looked at.

``` r

N <- 10000
alpha <- 0.05
reported <- c(0.45, 0.35, 0.20)   # reported vote shares

# An assorter scores a ballot 1 for the winner, 0 for the loser, 1/2 otherwise
assorter <- function(winner, loser) {
  \(ballot) (1 + (ballot == winner) - (ballot == loser)) / 2
}

# One entry point for the data: the ballots as they are drawn
ballots <- observations()

# One martingale for each losing candidate, stopped when it rejects
tau <- above(1 / alpha)
pairwise <- lapply(c(2, 3), function(loser) {
  scores <- combine(assorter(winner = 1, loser = loser), ballots)
  eta0 <- (1 + reported[1] - reported[loser]) / 2   # the reported mean score
  mart <- alpha_mart(scores, eta0 = eta0, N = N)
  stopped(mart, stopping_time = tau)
})

# The audit: reject once both have rejected
audit <- sequential_test(min_process(pairwise), reject = tau)
```

### Reading the code against the diagram

The rule `tau` is applied to each martingale, which gives $`\tau_l`$,
and to their minimum, which gives $`\tau`$.

| Code | Box | What it does |
|----|----|----|
| `ballots <- observations()` | `ballots <- observations()` | The ballots $`X_t`$ as drawn, by candidate number. This is the only process that holds data. |
| `combine(assorter(1, loser), ballots)` | The two `combine(assorter(...))` boxes | Turns each ballot into a score $`A^{(l)}_t`$ of 0, ½ or 1. Both read the same `ballots`, so each ballot is stored once and scored twice. |
| `alpha_mart(scores, ...)` | `alpha_mart(scores, ...)` | The whole of the first diagram, with these scores as its `x`: $`M^{(l)}`$. |
| `stopped(mart, stopping_time = tau)` | `stopped(...)` | The martingale, frozen at the value it had when it first reached 20: $`M^{(l)}_{t \wedge \tau_l}`$. |
| `min_process(pairwise)` | `min_process(pairwise)` | The smaller of the two stopped martingales: $`M_t`$. |
| `sequential_test(..., reject = tau)` | `sequential_test(...)` | Rejects when that minimum reaches 20, at $`\tau`$. |

The [`lapply()`](https://rdrr.io/r/base/lapply.html) over the losing
candidates is the fork in the diagram: one pass through its body draws
one column.

Two things in this construction are worth a second look.

**Why the minimum.** The audit’s null is “at least one losing candidate
was not really beaten”. Whichever of the two nulls is true, the minimum
is no larger than that null’s own martingale, so the minimum is a valid
test of “either one”. It rejects only when both have.

**Why stopped.** Without
[`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md),
the minimum would reach 20 only if both martingales were above 20 *at
the same moment*. A martingale that rejected early and then drifted back
down would hold the audit up. Freezing each one at its rejection means
the minimum reaches 20 as soon as each has been there at some point.

### Running the audit

One call feeds everything. The first dozen ballots:

``` r

update(audit, new_x = c(1, 2, 3, 1, 1, 2, 1, 3, 3, 2, 3, 1))

value(ballots, Inf)
#>  [1] 1 2 3 1 1 2 1 3 3 2 3 1
```

Each piece can be inspected. The two sets of scores made from those
ballots:

``` r

value(combine(assorter(1, 2), ballots), Inf)
#>  [1] 1.0 0.0 0.5 1.0 1.0 0.0 1.0 0.5 0.5 0.0 0.5 1.0
value(combine(assorter(1, 3), ballots), Inf)
#>  [1] 1.0 0.5 0.0 1.0 1.0 0.5 1.0 0.0 0.0 0.5 0.0 1.0
```

and where the audit stands:

``` r

audit
#> Sequential test
#> Process: Minimum of 2 processes 
#> Reject H0 when: value >= 20 
#> Current value: 0.9402 
#> Number of observations: 12 
#> Decision: continue
```

Twelve ballots are not enough. Now a real sample, from an election that
went as reported:

``` r

set.seed(7)
election <- sample(rep(1:3, N * reported))

update(audit, new_x = election[1:1000])

decision(audit)
#> [1] "reject_H0"
stopping_time(audit)
#> [1] 314

# When each pairwise test rejected
vapply(pairwise, stopping_time, integer(1))
#> [1] 314 112
```

Candidate 3 is far behind and is ruled out quickly. Candidate 2 is
closer and takes longer, and the audit as a whole stops when that second
test does.

![The two stopped pairwise martingales and their minimum over the first
500 ballots, on a log
scale.](building-test-processes_files/figure-html/unnamed-chunk-21-1.png)

### As one function

Once it works, the construction can be wrapped up. The
[`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
moves inside, and takes a stream if the ballots are to be fetched from
somewhere.

``` r

plurality_audit <- function(winner, losers, reported, N, alpha = 0.05,
                            stream = NULL) {
  ballots <- observations(stream)
  tau <- above(1 / alpha)

  pairwise <- lapply(losers, function(loser) {
    scores <- combine(assorter(winner, loser), ballots)
    eta0 <- (1 + reported[winner] - reported[loser]) / 2
    stopped(alpha_mart(scores, eta0 = eta0, N = N), stopping_time = tau)
  })

  sequential_test(min_process(pairwise), reject = tau)
}

# Ballots arriving in a vector that grows as they are entered
entered <- election[1:200]
audit <- plurality_audit(
  winner = 1, losers = c(2, 3), reported = reported, N = N,
  stream = stream(vector_source(entered))
)

update(audit)       # fetches the 200 ballots entered so far
decision(audit)
#> [1] "continue"

entered <- election[1:400]
update(audit)       # fetches the 200 new ones
decision(audit)
#> [1] "reject_H0"
```

## Things to know

**Update any part; every part stays in step.** A process built from
others receives no data of its own. Its values are worked out, when
asked for, from the
[`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
underneath, so it does not matter which process
[`update()`](https://fleverest.github.io/seqan/reference/update.process.md)
is called on. The exception is two processes that each receive data
themselves, such as two separate
[`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md):
those must be updated together, and
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
stops with an error if they have seen different numbers of observations.

**[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
calls your function once per observation.** That is why
`combine(min, a, b)` means what it says. When a lot of data arrive at
once it is quicker to have the function called once with whole vectors,
which needs a vectorised function and `vectorised = TRUE`:

``` r

x <- observations()
a <- running_sum(x)
b <- combine(\(x) 3 * x, x, vectorised = TRUE)

update(x, new_x = c(1, 0, 2))
value(combine(min, a, b), Inf)
#> [1] 1 0 3
value(combine(pmin, a, b, vectorised = TRUE), Inf)
#> [1] 1 0 3
```

The functions in `alpha_mart()` are all written for whole vectors
([`ifelse()`](https://rdrr.io/r/base/ifelse.html),
[`pmin()`](https://rdrr.io/r/base/Extremes.html), plain arithmetic),
which is why they could be given with `vectorised = TRUE`. The assorters
are left to be called once per ballot, which is simpler to write and
fast enough. If a vectorised function is given without
`vectorised = TRUE` it still works, only more slowly; if a function that
is not vectorised is given with it,
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
stops with an error when the result has the wrong length.

**Values are worked out once.** A process keeps the path it has worked
out, and when more data arrive it adds the values for the new
observations only. So printing a test, reading its decision and plotting
its path cost one calculation between them, and feeding one observation
at a time costs no more in total than feeding them all at once. The
exception is a function given with `vectorised = TRUE`, which is called
again on the whole paths each time more data arrive: quicker for data
that arrive in bulk, slower for data that arrive one observation at a
time.

**Differences from SHANGRLA.** The ALPHA here follows Stark’s reference
implementation, including its shrink-trunc estimator and its defaults.
As there, `N = Inf` gives sampling with replacement:
[`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md)
is then $`\mu`$ throughout. Some displayed values differ once the null
has become certain or impossible, though the decision does not: here the
martingale is frozen when $`m_{t-1} \ge u`$, and it keeps moving on
draws of 0 when $`m_{t-1} = 0`$, where SHANGRLA reports 1. SHANGRLA also
reports p-values, $`\min\{1, 1 / M_t\}`$, where this returns the
martingale.

**[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)
and dplyr.**
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)
here is a method for [`stats::lag()`](https://rdrr.io/r/stats/lag.html).
dplyr has a
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md) of
its own that takes precedence when dplyr is attached; write
[`lagged()`](https://fleverest.github.io/seqan/reference/lag.process.md)
in that case, which is the same thing under a name of its own.

**When to use
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
instead.** A factor built with
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
suits quantities that are cheap to keep up to date. When each factor
needs something expensive, such as a model refitted to everything seen
so far, or when observations are scored several at a time, make the
factor process with
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md),
which takes a `conditional` function that chooses each factor from the
past. It scores any process, for instance the same assorter scores as
above: `product_process(batched(scores, conditional = choose))`. See
[`?batched`](https://fleverest.github.io/seqan/reference/batched.md).

[^1]: P. B. Stark (2023), “ALPHA: Audit that learns from previously
    hand-audited ballots”, *Annals of Applied Statistics* 17(1),
    [doi:10.1214/22-AOAS1646](https://doi.org/10.1214/22-AOAS1646).

[^2]: P. B. Stark (2020), “Sets of half-average nulls generate
    risk-limiting audits: SHANGRLA”, in *Financial Cryptography and Data
    Security: FC 2020 International Workshops*, Springer,
    [doi:10.1007/978-3-030-54455-3_23](https://doi.org/10.1007/978-3-030-54455-3_23).
