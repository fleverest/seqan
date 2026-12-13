# A factor for a batch of observations

Marks a factor as applying to several observations at once: it takes a
batch of `size` observations and returns a single value for all of them,
such as an e-value. A
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
process holds observations back until a batch is complete. For batch
\\k\\, `batch(e, size = s)` gives the factor \\E_k\\ and the size
\\s_k\\; see
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md).

A `conditional` function returns a `batch()` to choose the size of the
next batch and to carry `data` forward. For batches of a fixed size,
`batched(x, e, size = s)` does the same as
`batched(x, batch(e, size = s))`.

## Usage

``` r
batch(factor, size, data = NULL)
```

## Arguments

- factor:

  A function mapping a batch of `size` observations (a vector, or a
  matrix or data frame with one observation per row) to one value.

- size:

  The number of observations in the batch.

- data:

  Anything worth keeping about this batch, such as a fitted model to
  warm-start the next one. It is stored in the batch log, where a
  `conditional` function can read it back with
  [`last_batch()`](https://fleverest.github.io/seqan/reference/batched_state.md).

## Value

A `batch` object.

## Examples

``` r
# An e-variable for ten coin flips at a time: the likelihood ratio of the
# number of heads, for p = 0.7 against a fair coin.
heads_in_ten <- function(x) {
  dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
}

b <- batched(observations(), batch(heads_in_ten, size = 10))
ep <- product_process(b)
set.seed(1)
update(ep, new_x = rbinom(25, 1, 0.7))

n_pending(b)    # five flips are waiting for the third batch
#> [1] 5
value(ep, Inf)  # one entry per flip, changing only when a batch completes
#>  [1] 1.000000 1.000000 1.000000 1.000000 1.000000 1.000000 1.000000 1.000000
#>  [9] 1.000000 2.276932 2.276932 2.276932 2.276932 2.276932 2.276932 2.276932
#> [17] 2.276932 2.276932 2.276932 2.221893 2.221893 2.221893 2.221893 2.221893
#> [25] 2.221893
batches(b)
#>   size  n    factor    value data
#> 1   10 10 2.2769317 2.276932 NULL
#> 2   10 20 0.9758279 2.221893 NULL
```
