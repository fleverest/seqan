# Get n records from source

Get n records from source

## Usage

``` r
get_n(source, from, n, ...)
```

## Arguments

- source:

  A data_source object

- from:

  Starting position, 1-indexed

- n:

  Number of records to retrieve

- ...:

  Additional arguments passed to methods

## Value

At most `n` records: a vector, or a matrix or data frame with one record
per row. Empty if `from` is past the end of the source.
