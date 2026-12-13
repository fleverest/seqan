# Score a process in batches

A process of factors, made by scoring the values of another process: one
record at a time, or several at a time in batches. It is the factor
process to give
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
when an e-variable needs a whole batch of observations, or when each
factor is chosen from what came before.

Its value is the factor of a batch at the observation that completes the
batch, and 1 at every other observation. With batch \\k\\ of size
\\s_k\\ completed by observation \$\$n_k = s_1 + \dots + s_k, \quad n_0
= 0\$\$ and scored by a factor \\E_k\\ computed from \\A\_{n\_{k-1}+1},
\dots, A\_{n_k}\\, `B <- batched(A, ...)` is \$\$B_t = E_k \text{ if } t
= n_k \text{ for some } k, \quad B_t = 1 \text{ otherwise}\$\$

For example, with batches of ten:

|         |        |         |          |         |          |
|---------|--------|---------|----------|---------|----------|
| \\t\\   | 1 to 9 | 10      | 11 to 19 | 20      | 21 to 25 |
| \\B_t\\ | 1      | \\E_1\\ | 1        | \\E_2\\ | 1        |

Multiplying by 1 changes nothing, so the running product
`M <- product_process(B)`, \$\$M_t = \prod\_{i \le t} B_i = \prod\_{k :
n_k \le t} E_k\$\$ stands still while a batch fills and moves when it
completes.

## Usage

``` r
batched(x, factor = NULL, size = NULL, conditional = NULL)
```

## Arguments

- x:

  The [process](https://fleverest.github.io/seqan/reference/process.md)
  whose values are scored, such as
  [`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  or a
  [`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  of it.

- factor:

  A function mapping a batch of records to their factors, one per
  record, or a
  [`batch()`](https://fleverest.github.io/seqan/reference/batch.md). A
  batch of records is a vector, or a matrix or data frame with one
  record per row.

- size:

  With a function as `factor`: the number of records in each batch, for
  a function that gives one value for the whole batch.

- conditional:

  A function of the past of the batched process, returning the factor
  (or [`batch()`](https://fleverest.github.io/seqan/reference/batch.md))
  to use next. See the section below.

## Value

A [process](https://fleverest.github.io/seqan/reference/process.md).

## Details

Give exactly one of `factor` and `conditional`:

- `factor` uses the same factor throughout: a function giving one factor
  per record, or, with `size`, one factor for each batch of `size`
  records. `batched(x, e, size = 10)` and
  `batched(x, batch(e, size = 10))` are the same;
  [`batch()`](https://fleverest.github.io/seqan/reference/batch.md) is
  what a `conditional` function returns.

- `conditional` chooses each factor, and the size of its batch, from
  what has happened so far. Use it when the alternative is learned from
  the past, when the null for the next observation depends on the past
  (e.g. sampling without replacement), when the batch size is chosen as
  you go, or any mix of these.

Observations are held back until their batch is complete, because an
incomplete batch carries no evidence:

- [`n_pending()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  is the number of observations waiting for their batch, \\t - n_K\\
  once \\K\\ batches are complete.

- [`batches()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  lists the completed batches, one row per \\k\\.

- [`evidence()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  is the product of the factors so far.

Factors must be non-negative. They are kept on the log scale: if a
factor is an S7 object with a function-valued `log_f` property (as the
random variables of the ripr package are), that is used to get log
factors directly; otherwise the log of its values is taken.
`value(b, log = TRUE)` gives the log factors.

seqan only does the arithmetic. For the product to be an e-process each
factor must be an e-variable given what came before it, and seqan cannot
check that.

## Writing a conditional function

`conditional` is called once for each batch (or each record, when it
returns a plain factor), before any of that batch's observations are
scored. It is given the past of the batched process, from which it can
read, when choosing batch \\k\\:

- [`outcomes()`](https://fleverest.github.io/seqan/reference/batched_state.md):
  the observations scored so far, \\A_1, \dots, A\_{n\_{k-1}}\\.
  Observations still waiting for their batch are never shown.

- [`evidence()`](https://fleverest.github.io/seqan/reference/batched_state.md):
  the product of the factors so far, \\M\_{n\_{k-1}}\\. Use
  `evidence(past, log = TRUE)` for its logarithm.

- [`last_batch()`](https://fleverest.github.io/seqan/reference/batched_state.md)
  and
  [`batches()`](https://fleverest.github.io/seqan/reference/batched_state.md):
  the size, factor and stored `data` of the completed batches, so
  `last_batch(past)$size` is \\s\_{k-1}\\ and `last_batch(past)$factor`
  is \\E\_{k-1}\\.

It returns either a plain factor, for a single record, or a
[`batch()`](https://fleverest.github.io/seqan/reference/batch.md) giving
\\E_k\\ and \\s_k\\, which fixes how many observations the next factor
will be based on and can carry `data` forward to later calls. Outside
the function,
[`next_batch()`](https://fleverest.github.io/seqan/reference/batched_state.md)
asks for this choice ahead of the data, for instance to find out how
many observations to collect next.

What the function is given is the past, not the process.
[`value()`](https://fleverest.github.io/seqan/reference/value.md),
[`n_obs()`](https://fleverest.github.io/seqan/reference/n_obs.md),
[`n_pending()`](https://fleverest.github.io/seqan/reference/batched_state.md)
and
[`next_batch()`](https://fleverest.github.io/seqan/reference/batched_state.md)
are errors on it: the value of a batched process is its latest factor,
not the product, and the others would tell the function about
observations beyond \\n\_{k-1}\\.

For the same reason, do not read any other process inside the function.
Its value may already include observations beyond \\n\_{k-1}\\ when
`conditional` is called, and the choice would then depend on data it
should not have seen.

[`evidence()`](https://fleverest.github.io/seqan/reference/batched_state.md)
is the product of this process's own factors. It is the value of
`product_process(b)`, but not of a product that multiplies in anything
else as well.

A conditional function that needs a threshold or an error rate, say to
judge how much more data is needed, should take it from where the
function was defined.

## Examples

``` r
# Batches of a fixed size.
# H0: a coin is fair, against heads having probability 0.7, ten flips at
# a time.
heads_in_ten <- function(x) {
  dbinom(sum(x), 10, 0.7) / dbinom(sum(x), 10, 0.5)
}
flips <- observations()
b <- batched(flips, heads_in_ten, size = 10)
m <- product_process(b)

set.seed(1)
update(m, new_x = rbinom(25, 1, 0.7))
round(value(b, Inf), 3)   # 1, except where a batch completes
#>  [1] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 2.277 1.000 1.000
#> [13] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 0.976 1.000 1.000 1.000 1.000
#> [25] 1.000
round(value(m, Inf), 3)   # their running product
#>  [1] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 2.277 2.277 2.277
#> [13] 2.277 2.277 2.277 2.277 2.277 2.277 2.277 2.222 2.222 2.222 2.222 2.222
#> [25] 2.222
batches(b)[c("size", "n", "factor", "value")]
#>   size  n    factor    value
#> 1   10 10 2.2769317 2.276932
#> 2   10 20 0.9758279 2.221893
n_pending(b)
#> [1] 5

# A null that changes with the past (sampling without replacement).
# An urn holds 100 balls. H0: exactly 50 are red; the alternative says 60.
# Each draw removes a ball, so both hypotheses give the next draw a
# probability that depends on what has already been drawn.
urn <- function(past, n_balls = 100, red_null = 50, red_alt = 60) {
  scored <- outcomes(past)
  # Chance the next ball is red, if the urn started with `red` red balls
  p_red <- function(red) {
    min(max(red - sum(scored), 0) / (n_balls - length(scored)), 1)
  }
  p_null <- p_red(red_null)
  p_alt <- p_red(red_alt)
  function(x) ifelse(x == 1, p_alt / p_null, (1 - p_alt) / (1 - p_null))
}

m <- product_process(batched(observations(), conditional = urn))
set.seed(1)
update(m, new_x = sample(rep(c(1, 0), c(60, 40))))
# Drawing a 51st red ball is impossible under the null, so the e-process
# ends up infinite
value(m)
#> [1] Inf

# Choosing the batch size as you go.
# H0: a coin is fair. Score the flips in batches, with the alternative taken
# from the flips so far, and small batches once the evidence is strong.
adaptive <- function(past) {
  scored <- outcomes(past)
  p_hat <- (sum(scored) + 1) / (length(scored) + 2)
  size <- if (evidence(past) < 4) 20 else 5
  batch(
    function(x) dbinom(sum(x), size, p_hat) / dbinom(sum(x), size, 0.5),
    size = size,
    data = list(p_hat = p_hat)
  )
}

b <- batched(observations(), conditional = adaptive)
m <- product_process(b)
next_batch(b)$size  # how many flips the first e-value needs
#> [1] 20
set.seed(2)
update(m, new_x = rbinom(78, 1, 0.7))
batches(b)[c("size", "n", "factor", "value")]
#>   size  n   factor     value
#> 1   20 20 1.000000  1.000000
#> 2   20 40 7.577340  7.577340
#> 3    5 45 1.009216  7.647174
#> 4    5 50 0.482208  3.687529
#> 5   20 70 1.319654  4.866262
#> 6    5 75 3.406251 16.575711
n_pending(b)
#> [1] 3

# Batches of another process.
# Votes for candidates 1, 2 and 3. Two products share the same votes, each
# scoring its own recoding of them in batches of ten.
votes <- observations()
ten <- function(x) dbinom(sum(x), 10, 0.5) / dbinom(sum(x), 10, 1 / 3)
m_1 <- product_process(
  batched(combine(\(v) as.numeric(v == 1), votes), ten, size = 10)
)
m_2 <- product_process(
  batched(combine(\(v) as.numeric(v == 2), votes), ten, size = 10)
)
set.seed(1)
update(votes, new_x = sample(1:3, 45, replace = TRUE, prob = c(5, 3, 2)))
value(m_1)
#> [1] 21.09019
value(m_2)
#> [1] 0.04119177
```
