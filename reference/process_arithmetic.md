# Arithmetic on processes

`+`, `-`, `*`, `/` and `^` work on processes, observation by
observation, and give a process. Either side may be a single number. In
the notation of
[`vignette("notation")`](https://fleverest.github.io/seqan/articles/notation.md),
`C <- A * B` is \\C_t = A_t B_t\\ and `C <- 2 * A` is \\C_t = 2 A_t\\.

Each is a shorthand for
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md):
`A * B` is `combine(``` `*` ```, A, B, vectorised = TRUE)`.

## Arguments

- e1, e2:

  Processes, or one process and a single number.

## Value

A [process](https://fleverest.github.io/seqan/reference/process.md).

## Details

Before any data, the value is the same arithmetic on the starting
values. The result is
[`predictable()`](https://fleverest.github.io/seqan/reference/predictable.md)
when every process in it is.

## Examples

``` r
x <- observations()
total <- running_sum(x)
seen <- counter(x)

# A guess at a proportion, from the sum and the count
guess <- (1 + total) / (2 + seen)
update(x, new_x = c(1, 0, 1, 1))
value(guess, Inf)
#> [1] 0.6666667 0.5000000 0.6000000 0.6666667

# The same guess as it stood before each observation
value(lag(guess), Inf)
#> [1] 0.5000000 0.6666667 0.5000000 0.6000000
predictable(lag(guess) * 2 - 1)
#> [1] TRUE
```
