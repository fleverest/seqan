
<!-- README.md is generated from README.Rmd. Edit the .Rmd and re-knit. -->

# seqan

<!-- badges: start -->

[![R-CMD-check](https://github.com/fleverest/seqan/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/fleverest/seqan/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Tools for online sequential analysis in R: statistics and tests that are
updated as data arrive, and can be stopped as soon as they have seen
enough.

A seqan analysis is a **process**, something with a value after each
observation. Processes are built from one another like a formula, fed
data as they come in, and watched by **stopping rules** and **sequential
tests**.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("fleverest/seqan")
```

## A sequential test in a few lines

Is a coin fair? Bet against it: stake 40% of your wealth on heads at
each flip. If the coin is fair your wealth is unlikely ever to reach 20,
so reaching it rejects fairness at the 5% level, however long you keep
flipping.

``` r
stake_40 <- function(x) ifelse(x == 1, 1.4, 0.6)

wealth <- product_process(stake_40)
test <- sequential_test(wealth, reject = above(1 / 0.05))

set.seed(1)
flips <- rbinom(200, 1, 0.7)
update(test, new_x = flips[1:20])
decision(test)
#> [1] "continue"

update(test, new_x = flips[21:200])   # more data, whenever they arrive
decision(test)
#> [1] "reject_H0"
stopping_time(test)
#> [1] 32
```

<img src="man/figures/README-wealth-1.png" alt="Wealth over 200 flips on a log scale, crossing the rejection threshold of 20."  />

## Build a test like a formula

Processes combine with ordinary arithmetic. Here the stake is learned
from the flips so far, with no need to know the bias in advance:

``` r
flip  <- observations()
guess <- (1 + running_sum(flip)) / (2 + counter(flip))   # chance of heads so far
bet   <- combine(\(flip, p) ifelse(flip == 1, 2 * p, 2 * (1 - p)), flip, lag(guess))

learned <- sequential_test(product_process(bet), reject = above(1 / 0.05))
update(learned, new_x = flips)
stopping_time(learned)
#> [1] 58
```

`lag(guess)` is the guess as it stood *before* each flip, which is what
makes the bet fair. `predictable()` checks that a quantity uses only the
past:

``` r
predictable(guess)
#> [1] FALSE
predictable(lag(guess))
#> [1] TRUE
```

## What else is in the box

- **Running summaries** that stay up to date: `running_mean()`,
  `running_variance()`, `running_sum()`, `counter()`, and
  `remaining_mean()` for sampling without replacement.
- **Stopping rules** that compose: `above(20) | after(500)`, and
  `stopped()` to freeze a process at a stopping time.
- **Batches**: `batched()` scores observations several at a time, with a
  batch size and an alternative that can be chosen from the data so far.
- **Several hypotheses at once**: `min_process()` and `mean_process()`
  combine e-processes, for instance into a risk-limiting audit of an
  election.
- **Streams**: a process can fetch its own data from a vector or a file
  as it grows, with `update(test)`.
- **Wald’s SPRT**: `sprt()`.
- **Speed**: values are worked out once and extended as data arrive, so
  feeding one observation at a time stays cheap.

An e-variable is an ordinary function of the data, so one built
elsewhere, for instance by [ripr](https://github.com/fleverest/ripr),
can be passed in.

## Where to go next

- [Getting
  started](https://fleverest.github.io/seqan/articles/seqan.html) walks
  through sources, streams, processes and tests, with betting examples
  (`vignette("seqan")`).
- [Building test
  processes](https://fleverest.github.io/seqan/articles/building-test-processes.html)
  builds the ALPHA martingale and a risk-limiting audit of a plurality
  election from smaller processes, with a diagram of each
  (`vignette("building-test-processes")`).
- [Notation](https://fleverest.github.io/seqan/articles/notation.html)
  gives the mathematics that each function stands for, side by side with
  the code (`vignette("notation")`).
- The [reference](https://fleverest.github.io/seqan/reference/) lists
  every function.

## Acknowledgements

This package was developed during the 2025 NUMBAT Hackathon. We thank
[Monash NUMBATs](https://numbat.space/) and [Monash
EBS](https://www.monash.edu/business/ebs) for organising the event and
providing resources that enabled collaborative development.
