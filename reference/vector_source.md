# Source data from a vector or table in an environment.

The data are looked up afresh on every access, so records appended after
the source was created are seen by the source.

A record is one element of a vector, or one row of a matrix or data
frame.

## Usage

``` r
vector_source(x, env = parent.frame())
```

## Arguments

- x:

  The data: a variable (`x`), its name as a string (`"x"`), or an
  expression (`my_list$data`), evaluating to a vector, or to a matrix or
  data frame with one record per row.

- env:

  The environment in which `x` is evaluated. Enclosing environments are
  searched too.

## Value

A vector_source object.

## Examples

``` r

x <- c(1, 2, 3, 4, 5)
src <- vector_source(x)

# Returns c(1, 2, 3)
get_n(src, from = 1, n = 3)
#> [1] 1 2 3
# Returns c(4, 5)
get_rest(src, from = 4)
#> [1] 4 5

# The rows of a matrix are its records
counts <- rbind(c(3, 1), c(2, 2), c(0, 4))
rows <- vector_source(counts)
get_length(rows)
#> [1] 3
get_n(rows, from = 2, n = 1)
#>      [,1] [,2]
#> [1,]    2    2
```
