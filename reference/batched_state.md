# Inspect a batched process

What a
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
process has seen and done so far. The first four are also what a
`conditional` function reads the past with, to choose the next factor.

- `outcomes()`: the observations scored so far.

- `evidence()`: the product of the factors so far.

- `batches()`: the completed batches.

- `last_batch()`: the most recently completed batch.

- `n_pending()`: how many observations are waiting for their batch to be
  completed.

- `next_batch()`: the batch that will be scored next.

## Usage

``` r
outcomes(process)

evidence(process, log = FALSE)

n_pending(process)

batches(process)

last_batch(process)

next_batch(process)
```

## Arguments

- process:

  A
  [`batched()`](https://fleverest.github.io/seqan/reference/batched.md)
  process, or a
  [`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
  of one. Inside a `conditional` function, the past it is given, for
  `outcomes()`, `evidence()`, `batches()` and `last_batch()`.

- log:

  For `evidence()`: if `TRUE`, the log of the product.

## Value

- `outcomes()`: a vector, or a matrix or data frame with one observation
  per row; `NULL` if no data have been received.

- `evidence()`: a number; 1 before any batch is complete.

- `n_pending()`: an integer.

- `batches()`: a data frame with one row per completed batch: its
  `size`, the number of observations `n` scored once it completed, its
  `factor`, the `value` of the product after it, and a list column
  `data` holding what was stored with
  [`batch()`](https://fleverest.github.io/seqan/reference/batch.md).

- `last_batch()`: the last row of `batches()` as a list, or `NULL` if no
  batch has completed.

- `next_batch()`: a list with the `size` and `data` of the next batch.

## Details

In the notation of
[`vignette("notation")`](https://fleverest.github.io/seqan/articles/notation.md),
with \\K\\ batches complete after \\t\\ observations: `outcomes()` is
\\A_1, \dots, A\_{n_K}\\, `evidence()` is \\M\_{n_K} = E_1 \cdots E_K\\,
`n_pending()` is \\t - n_K\\, the rows of `batches()` give \\s_k\\,
\\n_k\\, \\E_k\\ and \\M\_{n_k}\\, and `next_batch()$size` is
\\s\_{K+1}\\.

Each also accepts a
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
whose factor is a batched process, and reads that.

`outcomes()` and the batch log are kept only when records are scored in
order, that is with `conditional` or a
[`batch()`](https://fleverest.github.io/seqan/reference/batch.md). With
a plain function as `factor` nothing is kept, `outcomes()` is `NULL` and
`batches()` is empty.

The next batch is normally chosen when its first observation arrives.
`next_batch()` calls `conditional` if that has not happened yet, and the
choice is then kept, so `conditional` is still called only once for each
batch.

## Examples

``` r
heads_in_ten <- function(x) {
  dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
}
b <- batched(observations(), heads_in_ten, size = 10)
set.seed(1)
update(b, new_x = rbinom(25, 1, 0.7))

outcomes(b)
#>  [1] 1 1 1 0 1 0 0 1 1 1 1 1 1 1 0 1 0 0 1 0
evidence(b)
#> [1] 2.221893
n_pending(b)
#> [1] 5
batches(b)
#>   size  n    factor    value data
#> 1   10 10 2.2769317 2.276932 NULL
#> 2   10 20 0.9758279 2.221893 NULL
last_batch(b)$factor
#> [1] 0.9758279
next_batch(b)$size
#> [1] 10
```
