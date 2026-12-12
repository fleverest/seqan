
<!-- README.md is generated from README.Rmd. Edit the .Rmd and re-knit. -->

# seqan

<!-- badges: start -->

[![R-CMD-check](https://github.com/fleverest/seqan/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/fleverest/seqan/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Tools for online sequential analysis in R.

seqan is for analyses that are updated as data arrive. It has three
kinds of building block:

- a **source** says where the data live (a vector, a file),
- a **stream** keeps track of how much of a source has been read, and
- a **process** is updated with new data, fed to it directly or fetched
  from a stream. Sequential **tests**, which can stop once they reach a
  decision, are processes too.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("fleverest/seqan")
```

## Sources, streams and processes

These examples involve no testing: they show how data reach a process,
using the simplest one there is, a counter.

### Using a local vector as a data source

``` r
x <- c(4, 2, 1, 5, 3)
src <- vector_source(x)

get_n(src, 1, 3)
```

    ## [1] 4 2 1

``` r
get_rest(src, 3)
```

    ## [1] 1 5 3

``` r
get_length(src)
```

    ## [1] 5

``` r
# Peek inside.
str(src)
```

    ## <seqan::vector_source>
    ##  @ description: chr "Vector 'x'"
    ##  @ expr       : symbol x
    ##  @ env        : <environment: R_GlobalEnv>

### Using a stream

``` r
s <- stream(source = src, transform_records = function(x) x + 1)

s
```

    ## <seqan::stream>
    ##  @ source           : <seqan::vector_source>
    ##  .. @ description: chr "Vector 'x'"
    ##  .. @ expr       : symbol x
    ##  .. @ env        : <environment: R_GlobalEnv> 
    ##  @ transform_records: function (x)  
    ##  @ state            : <environment: 0x556a4ed586e0>

``` r
as.list(s@state)
```

    ## $current_idx
    ## [1] 1

``` r
fetch(s)
```

    ## [1] 5 3 2 6 4

``` r
fetch(s)
```

    ## numeric(0)

``` r
x <- c(x, c(8, 5))

fetch(s)
```

    ## [1] 9 6

``` r
s
```

    ## <seqan::stream>
    ##  @ source           : <seqan::vector_source>
    ##  .. @ description: chr "Vector 'x'"
    ##  .. @ expr       : symbol x
    ##  .. @ env        : <environment: R_GlobalEnv> 
    ##  @ transform_records: function (x)  
    ##  @ state            : <environment: 0x556a4ed586e0>

``` r
as.list(s@state)
```

    ## $current_idx
    ## [1] 8

### Using a simple statistic, with no data source

``` r
n_seen <- counter()

n_seen
```

    ## Counter
    ## Number of observations: 0 
    ## Stream attached: No

``` r
value(n_seen)
```

    ## integer(0)

``` r
update(n_seen, new_x = c(2, 1, 7))

n_seen
```

    ## Counter
    ## Number of observations: 3 
    ## Stream attached: No

``` r
value(n_seen)  # current value
```

    ## [1] 3

``` r
value(n_seen, Inf)  # history of all values
```

    ## [1] 1 2 3

``` r
update(n_seen, new_x = c(-1, 5, 3))
value(n_seen)
```

    ## [1] 6

``` r
value(n_seen, Inf)
```

    ## [1] 1 2 3 4 5 6

``` r
is_stopped(n_seen)  # always FALSE, since no stopping rule
```

    ## [1] FALSE

``` r
reset(n_seen)
value(n_seen)
```

    ## integer(0)

``` r
value(n_seen, Inf)
```

    ## integer(0)

``` r
update(n_seen, new_x = c(1, 3, 2))
value(n_seen)
```

    ## [1] 3

``` r
value(n_seen, Inf)
```

    ## [1] 1 2 3

``` r
# Peek inside...
str(n_seen)
```

    ## <seqan::counter>
    ##  @ stream     : NULL
    ##  @ description: chr "Data point counter"
    ##  @ state      : <environment: 0x556a507fde40>

``` r
as.list(n_seen@state)
```

    ## $values
    ## [1] 1 2 3
    ## 
    ## $n
    ## [1] 3

### Using a simple statistic, with a local data source

``` r
reset(s)

n_seen2 <- counter(s)

n_seen2
```

    ## Counter
    ## Number of observations: 0 
    ## Stream attached: Yes

``` r
update(n_seen2)

n_seen2
```

    ## Counter
    ## Number of observations: 7 
    ## Stream attached: Yes

``` r
value(n_seen2)
```

    ## [1] 7

``` r
x <- c(x, c(8, 9))
update(n_seen2)

n_seen2
```

    ## Counter
    ## Number of observations: 9 
    ## Stream attached: Yes

``` r
value(n_seen2)
```

    ## [1] 9

## Sequential tests

A sequential test looks at the data as they arrive and may stop as soon
as the evidence is strong enough. The tests below are fed directly with
`update(test, new_x = ...)`, but each can also be given a stream,
exactly like the counter above.

### Wald’s sequential probability ratio test

Is a coin fair (`p = 0.5`), or biased towards heads (`p = 0.7`)? The
SPRT adds up the log-likelihood ratio of each flip, and stops the first
time the total leaves the interval between its two thresholds: above it
rejects the null, below it accepts the null.

``` r
llr <- function(x) ifelse(x == 1, log(0.7 / 0.5), log(0.3 / 0.5))

test <- sprt(llr, alpha = 0.05, beta = 0.05)

set.seed(37)
flips <- rbinom(300, 1, 0.7)  # the coin really is biased
update(test, new_x = flips[1:10])

test
```

    ## Sequential Probability Ratio sequential_test
    ## Current LLR: 1.6701 
    ## Decision thresholds: [ -2.9444 , 2.9444 ]
    ## Error rates: α = 0.05 , β = 0.05 
    ## Number of observations: 10 
    ## Decision: continue 
    ## Stream attached: No

``` r
update(test, new_x = flips[11:60])

test
```

    ## Sequential Probability Ratio sequential_test
    ## Current LLR: 3.2424 
    ## Decision thresholds: [ -2.9444 , 2.9444 ]
    ## Error rates: α = 0.05 , β = 0.05 
    ## Number of observations: 60 
    ## Stopping time: 39 
    ## Decision: reject_H0 
    ## Stream attached: No

<img src="man/figures/README-sprt-path-1.png" alt="The SPRT's log-likelihood ratio after each flip, rising until it crosses the upper threshold."  />

The dashed lines are the two thresholds, and the dot marks the stopping
time.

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

In seqan this is a `product_process()`: the running product of one
factor per flip. seqan only does the multiplying. When each factor is an
e-variable given the flips before it, as here, the product is an
e-process, and that is what makes the test valid:

``` r
stake_40 <- function(x) ifelse(x == 1, 1.4, 0.6)

fixed <- product_process(stake_40, alpha = 0.05)
update(fixed, new_x = flips[1:10])

fixed
```

    ## Product process
    ## Current value: 5.313 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 10 
    ## Decision: continue 
    ## Stream attached: No

``` r
value(fixed)       # current wealth
```

    ## [1] 5.312841

``` r
value(fixed, Inf)  # wealth after each flip
```

    ##  [1] 1.400000 1.960000 2.744000 3.841600 2.304960 1.382976 1.936166 2.710633
    ##  [9] 3.794886 5.312841

``` r
update(fixed, new_x = flips[11:300])

fixed
```

    ## Product process
    ## Current value: 1.077e+14 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 300 
    ## Stopping time: 57 
    ## Decision: reject_H0 
    ## Stream attached: No

Unlike the SPRT, an e-process can only reject the null or carry on; it
never accepts it. And its guarantee holds however long you keep looking,
which is why it is still happy to be updated after it has rejected: the
decision and stopping time stay frozen, but your wealth keeps moving.

### Learning how to bet: a plug-in strategy

Staking 40% is a good bet if the coin lands heads 70% of the time, which
you would not normally know. Instead you can learn the stake as you go,
using only the flips already seen. With `conditional`, the e-variable
for each flip is chosen from the flips before it: `conditional` is given
the e-process, and `outcomes()` returns the flips it has scored so far.

Here the stake follows the proportion of heads so far (smoothed, so that
it starts at zero): if heads has come up a fraction `p_hat` of the time,
stake `2 * p_hat - 1` of your wealth on heads, or on tails when that is
negative.

``` r
plug_in <- function(ep) {
  past <- outcomes(ep)
  p_hat <- (sum(past) + 1) / (length(past) + 2)
  function(x) ifelse(x == 1, 2 * p_hat, 2 * (1 - p_hat))
}

learned <- product_process(conditional = plug_in, alpha = 0.05)
update(learned, new_x = flips)

learned
```

    ## Product process
    ## Current value: 1.331e+13 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 300 
    ## Stopping time: 73 
    ## Decision: reject_H0 
    ## Stream attached: No

Because every stake is decided before its flip, the bet is still fair
under the null and the same guarantee applies.

<img src="man/figures/README-betting-paths-1.png" alt="Wealth of the fixed and plug-in bettors over the first 120 flips, on a log scale, both crossing the rejection threshold of 20 dollars."  />

The plot shows the first 120 flips; the dashed line is the \$20 needed
to reject, and the dots mark the stopping times. The fixed bettor
happens to know the right stake and gets there first; the plug-in bettor
pays a price for learning it, but would win against any bias, in either
direction:

``` r
tails_heavy <- product_process(conditional = plug_in, alpha = 0.05)
update(tails_heavy, new_x = 1 - flips)
stopping_time(tails_heavy)
```

    ## [1] 73

``` r
unlucky <- product_process(stake_40, alpha = 0.05)
update(unlucky, new_x = 1 - flips)
decision(unlucky)
```

    ## [1] "continue"

``` r
value(unlucky)
```

    ## [1] 1.78441e-37

### When the null changes as you sample

`conditional` is not only for learning how to bet. It also handles data
that are not independent, where what the null says about the next record
depends on the records so far.

An urn holds 100 balls. The null says exactly 50 are red; you suspect 60
are. Balls are drawn without replacement, so each draw changes the
chance that the next one is red, under both hypotheses.

``` r
urn <- function(ep, n_balls = 100, red_null = 50, red_alt = 60) {
  past <- outcomes(ep)
  # Chance the next ball is red, if the urn started with `red` red balls
  p_red <- function(red) {
    min(max(red - sum(past), 0) / (n_balls - length(past)), 1)
  }
  p_null <- p_red(red_null)
  p_alt <- p_red(red_alt)
  function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
}

draws <- sample(rep(c(1, 0), c(60, 40)))  # the urn really has 60 red balls

ep <- product_process(conditional = urn, alpha = 0.05)
update(ep, new_x = draws)

ep
```

    ## Product process
    ## Current value: Inf 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 100 
    ## Stopping time: 72 
    ## Decision: reject_H0 
    ## Stream attached: No

The wealth ends up infinite: drawing a 51st red ball is impossible under
the null, which settles the matter.

### Scoring observations in batches

Some e-variables give a single e-value for a whole batch of
observations. Wrap one in `batch()` to say how many observations it
needs, and the e-process will hold observations back until the batch is
complete.

Here each e-value is the likelihood ratio of the number of heads in ten
flips.

``` r
heads_in_ten <- function(x) dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)

batched <- product_process(batch(heads_in_ten, size = 10), alpha = 0.05)
update(batched, new_x = flips[1:25])

batched
```

    ## Product process
    ## Current value: 2.222 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 25 
    ## Decision: continue 
    ## Stream attached: No 
    ## Observations waiting for their batch: 5

``` r
value(batched, Inf)
```

    ##  [1] 1.000000 1.000000 1.000000 1.000000 1.000000 1.000000 1.000000 1.000000
    ##  [9] 1.000000 5.312841 5.312841 5.312841 5.312841 5.312841 5.312841 5.312841
    ## [17] 5.312841 5.312841 5.312841 2.221893 2.221893 2.221893 2.221893 2.221893
    ## [25] 2.221893

The path has one entry per flip, but only moves at the flip that
completes a batch: an incomplete batch carries no evidence. Five flips
are still waiting.

`conditional` can return a `batch()` too, which lets it choose the size
of each batch as it goes, and pass `data` on to the next call. It can
base that choice on anything the e-process has done so far: the
outcomes, its current value, and the log of completed batches.

This bettor estimates the bias from the flips so far, and asks for
roughly as many flips as that estimate suggests are still needed to
reach the threshold.

``` r
adaptive <- function(ep) {
  past <- outcomes(ep)
  p_hat <- (sum(past) + 1) / (length(past) + 2)

  # Expected log-wealth gained per flip, if the estimate is right
  growth <- p_hat * log(2 * p_hat) + (1 - p_hat) * log(2 * (1 - p_hat))
  still_needed <- log(1 / ep@alpha) - value(ep, log = TRUE)
  size <- if (length(past) == 0) 8 else ceiling(max(still_needed, 1) / growth)
  size <- min(max(size, 4), 64)

  batch(
    function(x) dbinom(sum(x), size, p_hat) / dbinom(sum(x), size, 0.5),
    size = size,
    data = list(p_hat = p_hat)
  )
}

sized <- product_process(conditional = adaptive, alpha = 0.05)
next_batch(sized)$size  # how many flips to collect first
```

    ## [1] 8

``` r
update(sized, new_x = flips)

stopping_time(sized)
```

    ## [1] 108

``` r
head(batches(sized)[c("size", "n", "factor", "value")])
```

    ##   size   n      factor        value
    ## 1    8   8   1.0000000 1.000000e+00
    ## 2   37  45   1.7991291 1.799129e+00
    ## 3   63 108 174.2856876 3.135625e+02
    ## 4   15 123  22.8292777 7.158404e+03
    ## 5   12 135   0.7976771 5.710095e+03
    ## 6   14 149  19.0332891 1.086819e+05

Batching has a price: evidence only arrives when a batch completes, so
this bettor stops later than the flip-by-flip ones above, at the end of
its third batch. It is worth paying when the e-variable is expensive to
build, or only exists for batches.

### Using e-variables from other packages

An e-variable is any function from a batch of records to their e-values,
and a record can be a row of a matrix as well as an element of a vector.
The e-variables built by the [ripr](https://github.com/fleverest/ripr)
package are functions of this kind, with one row of counts per batch of
observations, so they can be passed to `product_process()` as they are.

## Acknowledgements

This package was developed during the 2025 NUMBAT Hackathon. We thank
[Monash NUMBATs](https://numbat.space/) and [Monash
EBS](https://www.monash.edu/business/ebs) for organising the event and
providing resources that enabled collaborative development.
