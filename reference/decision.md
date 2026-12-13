# Get the current test decision

Get the current test decision

## Usage

``` r
decision(test, ...)
```

## Arguments

- test:

  A
  [`sequential_test()`](https://fleverest.github.io/seqan/reference/sequential_test.md)

- ...:

  Additional arguments passed to methods

## Value

Character string indicating the current decision: `"continue"`
(insufficient evidence), `"reject_H0"` (reject the null hypothesis), or
`"accept_H0"` (accept the null hypothesis)
