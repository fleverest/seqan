# Stopping rules

A stopping rule says when to stop watching a process: it turns the path
of a process into a stopping time \\\tau\\, the first observation at
which the rule fires. Applied to a process \\M\\:

- `above(threshold)` fires the first time the value is at or above
  `threshold`. `tau <- above(c)` is \$\$\tau = \min\\t \ge 1 : M_t \ge
  c\\\$\$

- `below(threshold)` fires the first time the value is at or below
  `threshold`. `tau <- below(c)` is \$\$\tau = \min\\t \ge 1 : M_t \le
  c\\\$\$

- With `log = TRUE`, `above()` and `below()` compare the log of the
  value with `threshold` instead.

- `after(n)` fires at the `n`th observation: \\\tau = n\\.

- `tau1 | tau2` fires as soon as either rule has fired (the earlier of
  the two stopping times, \\\tau_1 \wedge \tau_2\\).

- `tau1 & tau2` fires once both rules have fired (the later of the two
  stopping times, \\\tau_1 \vee \tau_2\\). The rules need not be firing
  at the same moment.

- `stopping_rule(fires)` makes a rule of your own.

Stopping rules are used in two places:
[`stopped()`](https://fleverest.github.io/seqan/reference/stopped.md)
freezes a process at a stopping time, and
[`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)
makes a decision at one. `stopping_time(tau, process)` gives the
stopping time itself.

## Usage

``` r
stopping_rule(fires, label = "custom rule")

above(threshold, log = FALSE)

below(threshold, log = FALSE)

after(n)
```

## Arguments

- fires:

  A function given the values of the process after each observation so
  far (a numeric vector with one entry per observation, the latest
  last), returning `TRUE` if the rule fires at the latest one and
  `FALSE` otherwise

- label:

  A short description of the rule, used when printing

- threshold:

  A single number, on the scale of `value(process)`, or of its log when
  `log = TRUE`

- log:

  If `TRUE`, compare the log of the value with `threshold`

- n:

  A whole number of observations, at least 1

## Value

A `stopping_rule` object.

## Details

A stopping time must be decided by what has been seen so far: whether to
stop at an observation cannot depend on later ones. The rules built here
all respect that. A rule made with `stopping_rule()` does so by
construction, because `fires` is only ever shown the path up to the
observation in question. It is called once for each observation until it
returns `TRUE`, so it is slower than the built-in rules on long paths.

A rule carries no guarantee by itself. `above(1 / alpha)` controls the
Type I error at `alpha` when the process is an e-process (see
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md));
applied to, say, a running mean it is still a stopping rule, but nothing
is promised about error rates.

Rules do not fire before any data: the value a process starts at is not
part of its path.

`above()` and `below()` compare on the scale you ask for, and nothing is
converted behind your back: by default the values `value(process)`
gives, and with `log = TRUE` the values `value(process, log = TRUE)`
gives (or the log of the values, for a process without a `log`
argument). The two can disagree in the last decimal place. A
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
keeps its total as a log, so its values are rounded when they are
converted back. If it matters whether a product sitting exactly on a
threshold counts as having reached it, or the values are too large or
small to be represented, give the threshold on the log scale:
`above(log(20), log = TRUE)`.

## Examples

``` r
# H0: a coin is fair, against heads having probability 0.7
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5
ep <- product_process(lr)
set.seed(1)
update(ep, new_x = rbinom(200, 1, 0.7))

stopping_time(above(20), ep)
#> [1] 32

# Stop at 20, or after 30 flips, whichever comes first
stopping_time(above(20) | after(30), ep)
#> [1] 30

# A rule of your own: two rises of at least 30% in a row
tau <- stopping_rule(
  function(path) {
    n <- length(path)
    n >= 3 && all(path[(n - 1):n] >= 1.3 * path[(n - 2):(n - 1)])
  },
  label = "two rises in a row"
)
stopping_time(tau, ep)
#> [1] 3
```
