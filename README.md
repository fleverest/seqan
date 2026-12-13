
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

Is a coin fair? Bet against it. Start with \$1 and stake 40% of your
wealth on heads at each flip. If the coin is fair, you are unlikely to
turn that \$1 into \$20: by Ville’s inequality this happens at most 5%
of the time, however long you keep flipping. So reaching \$20 rejects
fairness at the 5% level.

``` r
stake_40 <- function(x) ifelse(x == 1, 1.4, 0.6)

wealth <- product_process(stake_40)
test <- sequential_test(wealth, reject = above(20))

set.seed(1)
flips <- rbinom(200, 1, 0.7)
update(test, new_x = flips[1:20])
decision(test)
#> [1] "continue"

update(test, new_x = flips[21:50])   # more data, whenever they arrive
decision(test)
#> [1] "reject_H0"
stopping_time(test)
#> [1] 32
```

<img src="man/figures/README-wealth-1.png" alt="Wealth in dollars over 50 flips on a log scale, starting at 1 and crossing the rejection threshold of 20."  />

## Learning to bet

Staking 40% is a good bet only if you already know the coin favours
heads that strongly. The stake can be learned instead: estimate the
chance of heads from the flips so far, and bet accordingly.

``` r
flip  <- observations()
p_hat <- (1 + running_sum(flip)) / (2 + counter(flip))   # chance of heads so far
bet   <- combine(\(flip, p) ifelse(flip == 1, 2 * p, 2 * (1 - p)), flip, lag(p_hat))

learned <- sequential_test(product_process(bet), reject = above(20))
update(learned, new_x = flips)
stopping_time(learned)
#> [1] 58
```

Processes such as `p_hat` are built from one another with ordinary
arithmetic and kept up to date as data arrive. `lag(p_hat)` is the
estimate as it stood *before* each flip, which is what makes the bet
fair, and `predictable()` checks that a quantity uses only the past:

``` r
predictable(p_hat)
#> [1] FALSE
predictable(lag(p_hat))
#> [1] TRUE
```

## Where to go next

- [Getting
  started](https://fleverest.github.io/seqan/articles/seqan.html) walks
  through sources, streams, processes and tests, with more betting
  examples (`vignette("seqan")`).
- [Building test
  processes](https://fleverest.github.io/seqan/articles/building-test-processes.html)
  builds a risk-limiting audit of an election from smaller processes,
  with a diagram of each step (`vignette("building-test-processes")`).
- [Notation](https://fleverest.github.io/seqan/articles/notation.html)
  gives the mathematics that each function stands for, side by side with
  the code (`vignette("notation")`).
- The [reference](https://fleverest.github.io/seqan/reference/) lists
  every function.

## Acknowledgements

Development of this package began at the 2025 NUMBAT Hackathon. We thank
[Monash NUMBATs](https://numbat.space/) and [Monash
EBS](https://www.monash.edu/business/ebs) for organising the event and
providing resources that enabled collaborative development.
