# Counter

A simple process that counts the number of records seen so far: the
elements of a vector, or the rows of a matrix or data frame.
`B <- counter(A)` is \\B_t = t\\, with \\B_0 = 0\\.

## Usage

``` r
counter(x = NULL, stream = NULL)
```

## Arguments

- x:

  What to summarise: a
  [process](https://fleverest.github.io/seqan/reference/process.md), or
  a [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from. `NULL` (the default) to feed data directly with
  `update(process, new_x = data)`.

- stream:

  Optional
  [stream](https://fleverest.github.io/seqan/reference/stream.md) to
  fetch data from, as an alternative to giving it as `x`.

## Value

A [process](https://fleverest.github.io/seqan/reference/process.md).

## Examples

``` r

n_seen <- counter()
update(n_seen, new_x = c(1, 2, 3))
value(n_seen)
#> [1] 3
```
