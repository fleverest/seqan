# Sequential test

A sequential hypothesis test: a process to watch, and stopping rules
saying when to reject or accept the null hypothesis. The decision is
made by whichever rule fires first, and is `"continue"` until one does.

## Usage

``` r
sequential_test(process, reject = NULL, accept = NULL)
```

## Arguments

- process:

  The [process](https://fleverest.github.io/seqan/reference/process.md)
  to watch

- reject:

  A
  [stopping_rule](https://fleverest.github.io/seqan/reference/stopping_rule.md):
  the null hypothesis is rejected when it fires. `NULL` for a test that
  never rejects.

- accept:

  A
  [stopping_rule](https://fleverest.github.io/seqan/reference/stopping_rule.md):
  the null hypothesis is accepted when it fires. `NULL` (the default)
  for a test that never accepts.

## Value

A `sequential_test` object.

## Details

The test is a view of `process`, not a copy, and keeps no data of its
own: its decision is read off the path of the process. So

- updating the test and updating the process are the same thing;

- the process keeps moving after the test has stopped, but the decision
  and stopping time are fixed by the first rule to fire, and never
  change;

- several tests can watch one process, for instance at different error
  rates.

If both rules first fire at the same observation, the null is rejected.

What the test guarantees depends on the process and the rules, and seqan
cannot check it. The standard cases are:

- **An e-process, rejecting at `1 / alpha`.** If `process` is an
  e-process \\M\\ under the null (see
  [`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)),
  `reject = above(1 / alpha)` rejects at \$\$\tau = \min\\t \ge 1 : M_t
  \ge 1/\alpha\\\$\$ and has Type I error at most `alpha`, by Ville's
  inequality: \$\$P\_{H_0}(\tau \< \infty) \le \alpha\$\$

- **Wald's SPRT.** A likelihood-ratio process with both a `reject` and
  an `accept` rule; see
  [`sprt()`](https://fleverest.github.io/seqan/reference/sprt.md).

To end a test at some point whatever has happened, such as after a fixed
number of observations, test the
[`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
process:
`sequential_test(stopped(process, stopping_time = after(500)), ...)`.

[`value()`](https://fleverest.github.io/seqan/reference/value.md) and
[`n_obs()`](https://fleverest.github.io/seqan/reference/n_obs.md) give
those of the process being watched, and
[`value()`](https://fleverest.github.io/seqan/reference/value.md)
accepts whatever arguments it does, such as `log = TRUE`.

## Examples

``` r
# H0: a coin is fair. The likelihood ratio against p = 0.7 is an e-variable,
# so their running product is an e-process.
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
ep <- product_process(lr)

# A level 0.05 test
test <- sequential_test(ep, reject = above(1 / 0.05))

set.seed(1)
update(test, new_x = rbinom(200, 1, 0.7))
test
#> Sequential test
#> Process: Product process 
#> Reject H0 when: value >= 20 
#> Current value: 2576597 
#> Number of observations: 200 
#> Stopping time: 32 
#> Decision: reject_H0 
decision(test)
#> [1] "reject_H0"
stopping_time(test)
#> [1] 32

# A stricter test of the same e-process
strict <- sequential_test(ep, reject = above(1 / 0.001))
decision(strict)
#> [1] "reject_H0"

# The same test, giving up after 20 flips
short <- sequential_test(
  stopped(ep, stopping_time = after(20)),
  reject = above(1 / 0.05)
)
decision(short)
#> [1] "continue"
```
