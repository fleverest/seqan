# seqan

Tools for online sequential analysis in R.

seqan is for analyses that are updated as data arrive. Data reach an
analysis through three kinds of building block:

- a **source** says where the data live (a vector, a file),
- a **stream** keeps track of how much of a source has been read, and
- a **process** is updated with new data, fed to it directly or fetched
  from a stream.

On top of these, a **stopping rule** says when to stop watching a
process, and a **sequential test** pairs a process with rules for
rejecting or accepting a hypothesis.

## Installation

``` r

# install.packages("remotes")
remotes::install_github("fleverest/seqan")
```

## Sources, streams and processes

These examples involve no testing. They show how data reach a process,
using a common monitoring task: keeping the mean and variance of a set
of readings up to date as more of them arrive.

### A data source

A thermometer logs a temperature, in Fahrenheit, every so often. A
source wraps the vector the readings are collected in.

``` r

readings <- c(68.2, 67.6, 68.7, 69.8, 69.3)
src <- vector_source(readings)

get_length(src)
```

``` R
## [1] 5
```

``` r

get_n(src, from = 1, n = 3)
```

``` R
## [1] 68.2 67.6 68.7
```

``` r

get_rest(src, from = 3)
```

``` R
## [1] 68.7 69.8 69.3
```

### A stream

A stream remembers how much of a source has been read, and can transform
the records on their way through. This one converts the readings to
Celsius.

``` r

celsius <- stream(src, transform_records = function(x) (x - 32) / 1.8)

fetch(celsius)
```

``` R
## [1] 20.11111 19.77778 20.38889 21.00000 20.72222
```

``` r

fetch(celsius)  # nothing new yet
```

``` R
## numeric(0)
```

``` r

readings <- c(readings, 70.1, 68.9)
fetch(celsius)  # only the readings added since
```

``` R
## [1] 21.16667 20.50000
```

### A process, fed directly

A process is updated with new data and keeps the path of its value. Here
are a running mean and a running variance, fed by hand.

``` r

average <- running_mean()
spread <- running_variance()

update(average, new_x = c(20.1, 19.8, 20.4))
update(spread, new_x = c(20.1, 19.8, 20.4))

average
```

``` R
## Running mean
## Current value: 20.1 
## Number of observations: 3 
## Stream attached: No
```

``` r

value(average)       # the mean so far
```

``` R
## [1] 20.1
```

``` r

value(average, Inf)  # the mean after each reading
```

``` R
## [1] 20.10 19.95 20.10
```

``` r

value(spread)
```

``` R
## [1] 0.06
```

``` r

update(average, new_x = c(21.0, 20.7))
value(average)
```

``` R
## [1] 20.4
```

``` r

value(average, Inf)
```

``` R
## [1] 20.100 19.950 20.100 20.325 20.400
```

``` r

reset(average)
value(average)  # no data, no mean
```

``` R
## [1] NaN
```

Neither process stores the readings: each update only needs the new
ones.
[`running_variance()`](https://fleverest.github.io/seqan/reference/running_summaries.md)
gives the population variance, which divides by the number of readings;
[`var()`](https://rdrr.io/r/stats/cor.html) divides by one fewer.

### A process, fed from a stream

Give a process a stream and
[`update()`](https://fleverest.github.io/seqan/reference/update.process.md)
fetches whatever is new. Each process needs a stream of its own, because
a stream hands every record out once.

``` r

average <- running_mean(
  stream(src, transform_records = function(x) (x - 32) / 1.8)
)
spread <- running_variance(
  stream(src, transform_records = function(x) (x - 32) / 1.8)
)

update(average)
update(spread)

average
```

``` R
## Running mean
## Current value: 20.52 
## Number of observations: 7 
## Stream attached: Yes
```

``` r

spread
```

``` R
## Running variance
## Current value: 0.2036 
## Number of observations: 7 
## Stream attached: Yes
```

``` r

# Two more readings come in
readings <- c(readings, 71.4, 72.0)
update(average)
update(spread)

value(average)
```

``` R
## [1] 20.8642
```

``` r

value(spread)
```

``` R
## [1] 0.5700351
```

### Tables of records

A record can also be a row of a matrix or data frame, with a stream
picking out the number a process needs. Here each record is a reading
from one of two sensors, and the process follows the first sensor only.

``` r

log <- data.frame(
  sensor = c("a", "b", "a", "a", "b"),
  celsius = c(20.1, 23.4, 19.8, 20.4, 23.9)
)

sensor_a <- running_mean(stream(
  vector_source(log),
  transform_records = function(rows) rows$celsius[rows$sensor == "a"]
))
update(sensor_a)

value(sensor_a, Inf)
```

``` R
## [1] 20.10 19.95 20.10
```

``` r

n_obs(sensor_a)
```

``` R
## [1] 3
```

Two more processes are provided:
[`counter()`](https://fleverest.github.io/seqan/reference/counter.md)
simply counts records, and
[`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md)
is for sampling without replacement from a population of known size.
Given the mean of the whole population, usually the one a null
hypothesis claims, it tracks the mean of the part not yet sampled.

``` r

# An urn of 10 balls, half of them red under the null; a red draw scores 1
still_red <- remaining_mean(pop_size = 10, pop_mean = 0.5)
value(still_red)
```

``` R
## [1] 0.5
```

``` r

update(still_red, new_x = c(1, 1, 0, 1))
value(still_red, Inf)
```

``` R
## [1] 0.4444444 0.3750000 0.4285714 0.3333333
```

## Sequential tests

A process never stops by itself. A **stopping rule** says when to stop
watching one, and a **sequential test** is a process together with rules
for when to reject or accept a null hypothesis:

``` r

sequential_test(process, reject = above(20), accept = below(0.05))
```

The test makes whichever decision comes first, and until then its
decision is `"continue"`. The tests below are fed directly with
`update(test, new_x = ...)`, but the process underneath can also be
given a stream, exactly like the running mean above.

### Betting against a fair coin

An e-process is easiest to read as a bet. You start with \$1 and claim
the coin is *not* fair. Before each flip you stake a fraction of your
current wealth on heads, at the even odds a fair coin would justify. If
the coin is fair, no way of betting can be expected to make money, so
turning \$1 into \$20 would be surprising: it happens with probability
at most 1/20. That is the test: reject the null at level `alpha` once
your wealth reaches `1 / alpha`.

Staking 40% of your wealth on heads multiplies it by 1.4 when heads
comes up and by 0.6 when tails does. That multiplier is the *e-value* of
the flip, and the function giving it is the *e-variable*.

In seqan your wealth is a
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md):
the running product of one factor per flip. seqan only does the
multiplying. When each factor is an e-variable given the flips before
it, as here, the product is an e-process, and that is what makes
rejecting at `1 / alpha` a valid test. With $`F_t`$ the factor for flip
$`t`$ and $`M`$ your wealth,

``` math
M_0 = 1, \qquad M_t = \prod_{i \le t} F_i, \qquad
\tau = \min\{t : M_t \ge 1/\alpha\}.
```

``` r

stake_40 <- function(x) ifelse(x == 1, 1.4, 0.6)
alpha <- 0.05

wealth <- product_process(stake_40)
fixed <- sequential_test(wealth, reject = above(1 / alpha))

set.seed(37)
flips <- rbinom(300, 1, 0.7)  # the coin really is biased
update(fixed, new_x = flips[1:10])

fixed
```

``` R
## Sequential test
## Process: Product process 
## Reject H0 when: value >= 20 
## Current value: 5.313 
## Number of observations: 10 
## Decision: continue
```

``` r

value(wealth)       # current wealth
```

``` R
## [1] 5.312841
```

``` r

value(wealth, Inf)  # wealth after each flip
```

``` R
##  [1] 1.400000 1.960000 2.744000 3.841600 2.304960 1.382976 1.936166 2.710633
##  [9] 3.794886 5.312841
```

``` r

update(fixed, new_x = flips[11:300])

fixed
```

``` R
## Sequential test
## Process: Product process 
## Reject H0 when: value >= 20 
## Current value: 1.077e+14 
## Number of observations: 300 
## Stopping time: 57 
## Decision: reject_H0
```

The guarantee holds however long you keep looking, which is why the
process is still happy to be updated after the test has rejected: the
decision and stopping time are fixed, but your wealth keeps moving.

The test is only a way of looking at the process. It keeps no data of
its own, so several tests can watch the same wealth, here at a stricter
level:

``` r

strict <- sequential_test(wealth, reject = above(1 / 0.001))
stopping_time(fixed)
```

``` R
## [1] 57
```

``` r

stopping_time(strict)
```

``` R
## [1] 84
```

### Stopping rules and stopped processes

[`above()`](https://fleverest.github.io/seqan/reference/stopping_rule.md),
[`below()`](https://fleverest.github.io/seqan/reference/stopping_rule.md)
and
[`after()`](https://fleverest.github.io/seqan/reference/stopping_rule.md)
are stopping rules, and `|` and `&` combine them: `tau1 | tau2` stops as
soon as either has fired, `tau1 & tau2` once both have.
[`stopping_time()`](https://fleverest.github.io/seqan/reference/stopping_time.md)
applies a rule to a process:

``` r

stopping_time(above(1 / alpha), wealth)
```

``` R
## [1] 57
```

``` r

stopping_time(above(1 / alpha) | after(25), wealth)
```

``` R
## [1] 25
```

Thresholds are on the scale of
[`value()`](https://fleverest.github.io/seqan/reference/value.md). To
compare the log of the value instead, say so:
`above(log(20), log = TRUE)`.

[`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
freezes a process at a stopping time. It follows the original up to that
point and stays there afterwards:

``` r

banked <- stopped(wealth, stopping_time = above(1 / alpha))

value(wealth)  # still being bet
```

``` R
## [1] 1.077187e+14
```

``` r

value(banked)  # what you had when you first reached $20
```

``` R
## [1] 21.76402
```

`banked` is the process $`M_{t \wedge \tau}`$, with $`M`$ the wealth and
$`\tau`$ the stopping time. A stopped e-process is still an e-process,
whatever the stopping time. That makes
[`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
the way to end a test early: this one gives up after 25 flips, and so
never rejects.

``` r

impatient <- sequential_test(
  stopped(wealth, stopping_time = after(25)),
  reject = above(1 / alpha)
)
decision(impatient)
```

``` R
## [1] "continue"
```

### Learning how to bet: a plug-in strategy

Staking 40% is a good bet if the coin lands heads 70% of the time, which
you would not normally know. Instead you can learn the stake as you go,
using only the flips already seen.
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
makes a process of factors by scoring the observations, and with
`conditional` the e-variable for each flip is chosen from the flips
before it: `conditional` is given the past, and
[`outcomes()`](https://fleverest.github.io/seqan/reference/batched_state.md)
returns the flips scored so far.

Here the stake follows the proportion of heads so far (smoothed, so that
it starts at zero): if heads has come up a fraction `p_hat` of the time,
stake `2 * p_hat - 1` of your wealth on heads, or on tails when that is
negative. On paper, with $`\hat p_{t-1}`$ the proportion after $`t - 1`$
flips,

``` math
\hat p_{t-1} = \frac{1 + \sum_{i \le t-1} X_i}{2 + (t - 1)}, \qquad
F_t = \begin{cases} 2 \hat p_{t-1} & X_t = 1 \\
2 (1 - \hat p_{t-1}) & X_t = 0. \end{cases}
```

``` r

plug_in <- function(past) {
  scored <- outcomes(past)
  p_hat <- (sum(scored) + 1) / (length(scored) + 2)
  function(x) ifelse(x == 1, 2 * p_hat, 2 * (1 - p_hat))
}

learned <- sequential_test(
  product_process(batched(observations(), conditional = plug_in)),
  reject = above(1 / alpha)
)
update(learned, new_x = flips)

learned
```

``` R
## Sequential test
## Process: Product process 
## Reject H0 when: value >= 20 
## Current value: 1.331e+13 
## Number of observations: 300 
## Stopping time: 73 
## Decision: reject_H0
```

Because every stake is decided before its flip, the bet is still fair
under the null and the same guarantee applies.

![Wealth of the fixed and plug-in bettors over the first 120 flips, on a
log scale, both crossing the rejection threshold of 20
dollars.](reference/figures/README-betting-paths-1.png)

The plot shows the first 120 flips; the dashed line is the \$20 needed
to reject, and the dots mark the stopping times. The fixed bettor
happens to know the right stake and gets there first; the plug-in bettor
pays a price for learning it, but would win against any bias, in either
direction:

``` r

tails_heavy <- product_process(
  batched(observations(), conditional = plug_in)
)
update(tails_heavy, new_x = 1 - flips)
stopping_time(above(1 / alpha), tails_heavy)
```

``` R
## [1] 73
```

``` r

unlucky <- product_process(stake_40)
update(unlucky, new_x = 1 - flips)
stopping_time(above(1 / alpha), unlucky)
```

``` R
## [1] NA
```

``` r

value(unlucky)
```

``` R
## [1] 1.78441e-37
```

### When the null changes as you sample

A `conditional` function is not only for learning how to bet. It also
handles data that are not independent, where what the null says about
the next record depends on the records so far.

An urn holds 100 balls. The null says exactly 50 are red; you suspect 60
are. Balls are drawn without replacement, so each draw changes the
chance that the next one is red, under both hypotheses.

``` r

urn <- function(past, n_balls = 100, red_null = 50, red_alt = 60) {
  scored <- outcomes(past)
  # Chance the next ball is red, if the urn started with `red` red balls
  p_red <- function(red) {
    min(max(red - sum(scored), 0) / (n_balls - length(scored)), 1)
  }
  p_null <- p_red(red_null)
  p_alt <- p_red(red_alt)
  function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
}

draws <- sample(rep(c(1, 0), c(60, 40)))  # the urn really has 60 red balls

ep <- product_process(batched(observations(), conditional = urn))
update(ep, new_x = draws)

ep
```

``` R
## Product process
## Current value: Inf 
## Number of observations: 100 
## Factor: Observations, scored 
## Stream attached: No
```

``` r

stopping_time(above(1 / alpha), ep)
```

``` R
## [1] 72
```

The wealth ends up infinite: drawing a 51st red ball is impossible under
the null, which settles the matter.

### Scoring observations in batches

Some e-variables give a single e-value for a whole batch of
observations. Give one to
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
with the number of observations it needs. The result is a process of
factors that holds observations back until a batch is complete: it is
the e-value of a batch at the flip that completes it, and 1 at every
other flip.

Here each e-value is the likelihood ratio of the number of heads in ten
flips.

``` r

heads_in_ten <- function(x) dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)

in_tens <- batched(observations(), heads_in_ten, size = 10)
in_tens_wealth <- product_process(in_tens)
update(in_tens_wealth, new_x = flips[1:25])

round(value(in_tens, Inf), 2)
```

``` R
##  [1] 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 5.31 1.00 1.00 1.00 1.00 1.00
## [16] 1.00 1.00 1.00 1.00 0.42 1.00 1.00 1.00 1.00 1.00
```

``` r

round(value(in_tens_wealth, Inf), 2)
```

``` R
##  [1] 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 1.00 5.31 5.31 5.31 5.31 5.31 5.31
## [16] 5.31 5.31 5.31 5.31 2.22 2.22 2.22 2.22 2.22 2.22
```

``` r

n_pending(in_tens)
```

``` R
## [1] 5
```

Multiplying by 1 changes nothing, so the wealth has one entry per flip
but only moves at the flip that completes a batch: an incomplete batch
carries no evidence. Five flips are still waiting.

`conditional` can return a
[`batch()`](https://fleverest.github.io/seqan/reference/batch.md) too,
which lets it choose the size of each batch as it goes, and pass `data`
on to the next call. It can base that choice on anything that has
happened so far: the outcomes, the evidence (the product of the factors
so far), and the log of completed batches.

This bettor estimates the bias from the flips so far, and asks for
roughly as many flips as that estimate suggests are still needed to
reach the threshold. The batched process knows nothing about the test,
so the function takes the threshold from where it is defined.

``` r

adaptive <- function(past) {
  scored <- outcomes(past)
  p_hat <- (sum(scored) + 1) / (length(scored) + 2)

  # Expected log-wealth gained per flip, if the estimate is right
  growth <- p_hat * log(2 * p_hat) + (1 - p_hat) * log(2 * (1 - p_hat))
  still_needed <- log(1 / alpha) - evidence(past, log = TRUE)
  size <- if (length(scored) == 0) 8 else ceiling(max(still_needed, 1) / growth)
  size <- min(max(size, 4), 64)

  batch(
    function(x) dbinom(sum(x), size, p_hat) / dbinom(sum(x), size, 0.5),
    size = size,
    data = list(p_hat = p_hat)
  )
}

sized <- batched(observations(), conditional = adaptive)
sized_wealth <- product_process(sized)
next_batch(sized)$size  # how many flips to collect first
```

``` R
## [1] 8
```

``` r

update(sized_wealth, new_x = flips)

stopping_time(above(1 / alpha), sized_wealth)
```

``` R
## [1] 108
```

``` r

head(batches(sized)[c("size", "n", "factor", "value")])
```

``` R
##   size   n      factor        value
## 1    8   8   1.0000000 1.000000e+00
## 2   37  45   1.7991291 1.799129e+00
## 3   63 108 174.2856876 3.135625e+02
## 4   15 123  22.8292777 7.158404e+03
## 5   12 135   0.7976771 5.710095e+03
## 6   14 149  19.0332891 1.086819e+05
```

Batching has a price: evidence only arrives when a batch completes, so
this bettor stops later than the flip-by-flip ones above, at the end of
its third batch. It is worth paying when the e-variable is expensive to
build, or only exists for batches.

### Wald’s sequential probability ratio test

Is a coin fair (`p = 0.5`), or biased towards heads (`p = 0.7`)? The
SPRT follows the likelihood ratio of the flips so far, and stops the
first time it leaves the interval between two thresholds: above it
rejects the null, below it accepts the null.

[`sprt()`](https://fleverest.github.io/seqan/reference/sprt.md) is a
shorthand for exactly that: a
[`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)
of the
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
of likelihood ratios, with a `reject` and an `accept` rule.

``` r

llr <- function(x) ifelse(x == 1, log(0.7 / 0.5), log(0.3 / 0.5))

wald <- sprt(llr, alpha = 0.05, beta = 0.05)
update(wald, new_x = flips[1:10])

wald
```

``` R
## Sequential test
## Process: Likelihood ratio 
## Reject H0 when: log value >= 2.944 
## Accept H0 when: log value <= -2.944 
## Current value: 5.313 
## Number of observations: 10 
## Decision: continue
```

``` r

update(wald, new_x = flips[11:60])

wald
```

``` R
## Sequential test
## Process: Likelihood ratio 
## Reject H0 when: log value >= 2.944 
## Accept H0 when: log value <= -2.944 
## Current value: 25.59 
## Number of observations: 60 
## Stopping time: 39 
## Decision: reject_H0
```

![The SPRT's log-likelihood ratio after each flip, rising until it
crosses the upper threshold.](reference/figures/README-sprt-path-1.png)

The dashed lines are the two thresholds, and the dot marks the stopping
time.

### Several hypotheses at once

[`min_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
and
[`mean_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
combine processes that are fed the same data.

The minimum of several e-processes, one for each of several nulls, is an
e-process for “at least one of these nulls is true”. Rejecting when it
reaches `1 / alpha` is an intersection-union test: it rejects only when
every null is rejected. Each e-process is stopped when it first reaches
`1 / alpha`, so that they need not all be above it at the same moment.

Suppose the coin must be shown to favour heads by more than a little:
the null is that `p` is 0.5 *or* 0.55.

``` r

against <- function(p0) {
  function(x) ifelse(x == 1, 0.7 / p0, 0.3 / (1 - p0))
}
ep_50 <- product_process(against(0.5))
ep_55 <- product_process(against(0.55))

tau <- above(1 / alpha)
iut <- sequential_test(
  min_process(
    stopped(ep_50, stopping_time = tau),
    stopped(ep_55, stopping_time = tau)
  ),
  reject = tau
)
update(iut, new_x = flips)

stopping_time(tau, ep_50)
```

``` R
## [1] 57
```

``` r

stopping_time(tau, ep_55)
```

``` R
## [1] 75
```

``` r

stopping_time(iut)
```

``` R
## [1] 75
```

[`mean_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
goes the other way. A mean of e-processes with fixed weights is an
e-process when all the nulls are true together, so it tests their
intersection, and can reject on the strength of one component. The
weights must be fixed in advance: this is a bettor who splits their
wealth between the components once and lets each share ride. Rebalancing
between components as the data come in is a different construction,
which seqan does not offer yet.

### Building a test from other processes

A factor does not have to be a function of the data alone. It can be a
process built from other processes: the data themselves
([`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)),
running summaries of them, the value of a process before each
observation
([`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)),
and functions of several processes at once
([`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)).

Here is the plug-in bettor from above written that way. The guess at the
chance of heads is a process, and the bet uses it as it stood before
each flip.

``` r

flip <- observations()
guess <- combine(
  \(heads, t) (heads + 1) / (t + 2),
  running_sum(flip), counter(flip)
)
bet <- combine(\(flip, p) ifelse(flip == 1, 2 * p, 2 * (1 - p)), flip, lag(guess))

built <- product_process(bet)
update(built, new_x = flips)

all.equal(value(built, Inf), value(learned, Inf))
```

``` R
## [1] TRUE
```

[`vignette("building-test-processes")`](https://fleverest.github.io/seqan/articles/building-test-processes.md)
uses the same pieces to build the ALPHA martingale for sampling without
replacement, and then a risk-limiting audit of a plurality election,
with a diagram of each.
[`vignette("notation")`](https://fleverest.github.io/seqan/articles/notation.md)
gives the mathematics that each function stands for, side by side with
the code.

### Using e-variables from other packages

An e-variable is any function from a batch of records to their e-values,
and a record can be a row of a matrix as well as an element of a vector.
The e-variables built by the [ripr](https://github.com/fleverest/ripr)
package are functions of this kind, with one row of counts per batch of
observations, so they can be passed to
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
as they are.

## Acknowledgements

This package was developed during the 2025 NUMBAT Hackathon. We thank
[Monash NUMBATs](https://numbat.space/) and [Monash
EBS](https://www.monash.edu/business/ebs) for organising the event and
providing resources that enabled collaborative development.
