
# seqan

<!-- badges: start -->

[![R-CMD-check](https://github.com/fleverest/seqan/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/fleverest/seqan/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Tools for online sequential analysis in R.

## Installation

``` r
# install.packages("remotes")
remotes::install_github("fleverest/seqan")
```

## Demos and examples

### Using a local vector as a data source

``` r
x <- c(4, 2, 1, 5, 3)
src <- VectorSource(x)

get_n(src, 1, 3)
```

    ## [1] 4 2 1

``` r
get_rest(src, 3)
```

    ## [1] 1 5 3

``` r
get_length(src)
```

    ## [1] 5

``` r
# Peek inside.
str(src)
```

    ## <seqan::VectorSource>
    ##  @ description: chr "Vector 'x'"
    ##  @ expr       : symbol x
    ##  @ env        : <environment: R_GlobalEnv>

### Using a stream

``` r
stream <- Stream(source = src, transform_records = function(x) x + 1)

stream
```

    ## <seqan::Stream>
    ##  @ source           : <seqan::VectorSource>
    ##  .. @ description: chr "Vector 'x'"
    ##  .. @ expr       : symbol x
    ##  .. @ env        : <environment: R_GlobalEnv> 
    ##  @ transform_records: function (x)  
    ##  @ state            : <environment: 0x56414998ffb8>

``` r
as.list(stream@state)
```

    ## $current_idx
    ## [1] 1

``` r
fetch(stream)
```

    ## [1] 5 3 2 6 4

``` r
fetch(stream)
```

    ## numeric(0)

``` r
x <- c(x, c(8, 5))

fetch(stream)
```

    ## [1] 9 6

``` r
stream
```

    ## <seqan::Stream>
    ##  @ source           : <seqan::VectorSource>
    ##  .. @ description: chr "Vector 'x'"
    ##  .. @ expr       : symbol x
    ##  .. @ env        : <environment: R_GlobalEnv> 
    ##  @ transform_records: function (x)  
    ##  @ state            : <environment: 0x56414998ffb8>

``` r
as.list(stream@state)
```

    ## $current_idx
    ## [1] 8

### Using a simple statistic, with no data source

``` r
counter <- Counter()

counter
```

    ## Counter Statistic
    ## Number of observations: 0 
    ## Stream attached: No

``` r
value(counter)
```

    ## integer(0)

``` r
update(counter, new_x = c(2, 1, 7))

counter
```

    ## Counter Statistic
    ## Number of observations: 3 
    ## Stream attached: No

``` r
value(counter)  # current value
```

    ## [1] 3

``` r
value(counter, Inf)  # history of all values
```

    ## [1] 1 2 3

``` r
update(counter, new_x = c(-1, 5, 3))
value(counter)
```

    ## [1] 6

``` r
value(counter, Inf)
```

    ## [1] 1 2 3 4 5 6

``` r
is_stopped(counter)  # always FALSE, since no stopping rule
```

    ## [1] FALSE

``` r
reset(counter)
value(counter)
```

    ## integer(0)

``` r
value(counter, Inf)
```

    ## integer(0)

``` r
update(counter, new_x = c(1, 3, 2))
value(counter)
```

    ## [1] 3

``` r
value(counter, Inf)
```

    ## [1] 1 2 3

``` r
# Peek inside...
str(counter)
```

    ## <seqan::Counter>
    ##  @ stream     : NULL
    ##  @ description: chr "Data point counter"
    ##  @ state      : <environment: 0x56414b9e1030>

``` r
as.list(counter@state)
```

    ## $values
    ## [1] 1 2 3
    ## 
    ## $n
    ## [1] 3

### Using a simple statistic, with a local data source

``` r
reset(stream)

counter2 <- Counter(stream)

counter2
```

    ## Counter Statistic
    ## Number of observations: 0 
    ## Stream attached: Yes

``` r
update(counter2)

counter2
```

    ## Counter Statistic
    ## Number of observations: 7 
    ## Stream attached: Yes

``` r
value(counter2)
```

    ## [1] 7

``` r
x <- c(x, c(8, 9))
update(counter2)

counter2
```

    ## Counter Statistic
    ## Number of observations: 9 
    ## Stream attached: Yes

``` r
value(counter2)
```

    ## [1] 9

### Testing with an e-process

An e-process multiplies together one e-value per record and rejects the
null hypothesis the first time the product reaches `1 / alpha`. Here the
null is a fair coin, and the e-variable is the likelihood ratio against
`p = 0.7`.

``` r
lr <- function(x) ifelse(x == 1, 0.7, 0.3) / 0.5

ep <- e_process(lr, alpha = 0.05)

set.seed(1)
flips <- rbinom(200, 1, 0.7)
update(ep, new_x = flips[1:10])

ep
```

    ## E-process
    ## Current e-value: 2.277 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 10 
    ## Decision: continue 
    ## Stream attached: No

``` r
value(ep)  # current e-value
```

    ## [1] 2.276932

``` r
update(ep, new_x = flips[11:200])

ep
```

    ## E-process
    ## Current e-value: 2576597 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 200 
    ## Stopping time: 32 
    ## Decision: reject_H0 
    ## Stream attached: No

``` r
stopping_time(ep)
```

    ## [1] 32

The e-variable for each record can also be chosen from the records
before it, with `conditional`. This covers alternatives learned from the
past, as below, and nulls that depend on the past, such as sampling
without replacement (see `?e_process`).

``` r
plug_in <- function(past) {
  p_hat <- (sum(past) + 1) / (length(past) + 2)
  function(x) ifelse(x == 1, p_hat, 1 - p_hat) / 0.5
}

ep2 <- e_process(conditional = plug_in, alpha = 0.05)
update(ep2, new_x = flips)

ep2
```

    ## E-process
    ## Current e-value: 220688 
    ## Rejection threshold: 20 (alpha = 0.05 )
    ## Number of observations: 200 
    ## Stopping time: 58 
    ## Decision: reject_H0 
    ## Stream attached: No

Any function from a batch of records to e-values will do, including the
e-variables built by the [ripr](https://github.com/fleverest/ripr)
package, whose records are the rows of a matrix of counts.

## Acknowledgements

This package was developed during the 2025 NUMBAT Hackathon. We thank
[Monash NUMBATs](https://numbat.space/) and [Monash
EBS](https://www.monash.edu/business/ebs) for organising the event and
providing resources that enabled collaborative development.
