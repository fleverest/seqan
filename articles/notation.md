# Notation: reading seqan code as mathematics

Every function in seqan that makes a process corresponds to one line of
mathematics. This vignette fixes a notation in which the two can be read
side by side, so that a test written on paper can be typed in, and code
can be checked against the paper.

## Conventions

The data arrive one observation at a time:

``` math
X_1, X_2, X_3, \dots
```

A **process** $`A`$ is a sequence

``` math
A_1, A_2, A_3, \dots
```

in which $`A_t`$ is worked out from $`X_1, \dots, X_t`$ and nothing
later. Three rules hold throughout.

1.  **The subscript counts observations.** $`A_t`$ is the value of $`A`$
    once $`t`$ observations have been seen. In code, `value(A)` is
    $`A_t`$ for the current $`t`$, `n_obs(A)` is $`t`$, and
    `value(A, Inf)` is the path $`A_1, \dots, A_t`$.
2.  **$`A_0`$ is the value before any data**, where there is a
    meaningful one: what `value(A)` gives before the first observation.
    It is not part of the path. See the next section.
3.  **A capital with a time subscript, such as $`A_t`$, is usually a
    process.** Other symbols are ordinary functions and numbers.

Rule 1 has a consequence worth stating early. Many papers write
$`\eta_t`$ for an estimate that is *used* at observation $`t`$ and so
was computed from the first $`t - 1`$ observations. Here that quantity
is $`\eta_{t-1}`$: the subscript says how much data went in, not when
the value is used.

## The building blocks

| Code | Mathematics |
|:---|:---|
| `X <- observations()` | $`X_t`$, the data |
| `C <- combine(f, A, B)` | $`C_t = f(A_t, B_t)`$ |
| `B <- lag(A)` | $`B_t = A_{t-1}`$ |
| `B <- lag(A, k = 2)` | $`B_t = A_{t-2}`$ |
| `C <- A + B`, `C <- 2 * A` | $`C_t = A_t + B_t`$, $`C_t = 2 A_t`$ (likewise `-`, `/`, `^`) |
| `B <- counter(A)` | $`B_t = t`$ |
| `B <- running(A, f, start = b)` | $`B_0 = b, \quad B_t = f(B_{t-1}, A_t)`$ |
| `S <- running_sum(A)` | $`S_t = \sum_{i \le t} A_i`$ |
| `B <- running_mean(A)` | $`B_t = \frac{1}{t} \sum_{i \le t} A_i`$ |
| `V <- running_variance(A)` | $`V_t = \frac{1}{t} \sum_{i \le t} (A_i - B_t)^2`$, with $`B`$ the running mean |
| `B <- remaining_mean(A, pop_size = N, pop_mean = mu)` | $`B_t = \dfrac{N \mu - \sum_{i \le t} A_i}{N - t}`$ |
| `B <- product_process(A)` | $`B_0 = 1, \quad B_t = \prod_{i \le t} A_i`$ |
| `B <- batched(A, e, size = s)` | $`B_t = E_k`$ when $`t = n_k = ks`$, and $`1`$ otherwise; see [Batches](#batches) |
| `B <- stopped(A, stopping_time = tau)` | $`B_t = A_{t \wedge \tau}`$ |
| `C <- min_process(A, B)` | $`C_t = \min\{A_t, B_t\}`$ |
| `C <- mean_process(A, B, weights = w)` | $`C_t = w_1 A_t + w_2 B_t`$ |

Each row names its result, so the left side reads as the right: the
process assigned in the code is the one defined by the formula.

A few notes on the table.

- `lag(A)` at the first observation is $`A_0`$.
- [`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
  is applied at each $`t`$ separately. With `vectorised = TRUE` the
  mathematics is the same; `f` is simply handed all the values at once.
- [`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md)
  is the mean of what is left of a population of $`N`$ values with mean
  $`\mu`$, once $`A_1, \dots, A_t`$ have been removed from it.
- `product_process(f)` with a function `f` is a shorthand for the
  product of $`f(X_i)`$, the factor applied to the data directly. It is
  the same process as `product_process(combine(f, X))`.

Each row can be checked by typing it in:

``` r

x <- observations()
total <- running_sum(x)
update(x, new_x = c(3, 1, 4, 1, 5))

value(x, Inf)                                  # X_t
#> [1] 3 1 4 1 5
value(total, Inf)                              # sum of X_i up to t
#> [1]  3  4  8  9 14
value(lag(total), Inf)                         # the same, one step behind
#> [1] 0 3 4 8 9
value(combine(\(a, b) a - b, total, lag(total)), Inf)  # their difference: X_t
#> [1] 3 1 4 1 5
```

## Starting values

$`A_0`$ is the value of a process before any data. Some processes have a
natural one, and some have none:

| Process | $`A_0`$ |
|:---|:---|
| [`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md), [`batched()`](https://fleverest.github.io/seqan/reference/batched.md), [`min_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md), [`mean_process()`](https://fleverest.github.io/seqan/reference/process_algebra.md) | $`1`$ |
| [`counter()`](https://fleverest.github.io/seqan/reference/counter.md), [`running_sum()`](https://fleverest.github.io/seqan/reference/running_summaries.md) | $`0`$ |
| [`remaining_mean()`](https://fleverest.github.io/seqan/reference/remaining_mean.md) | $`\mu`$, the population mean |
| `running(A, f, start = b)` | $`b`$ |
| `combine(f, A, B)` | $`f(A_0, B_0)`$ |
| `lag(A)`, `stopped(A, ...)` | $`A_0`$ |
| [`observations()`](https://fleverest.github.io/seqan/reference/process_algebra.md) | none (`NA`) |
| [`running_mean()`](https://fleverest.github.io/seqan/reference/running_summaries.md), [`running_variance()`](https://fleverest.github.io/seqan/reference/running_summaries.md) | none (`NaN`) |

It matters in two places.
[`running()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
needs somewhere to begin. And `lag(A)` takes $`A_0`$ as its first value,
so **anything lagged into a bet needs a defined starting value**.
`lag(running_mean(x))` is `NaN` at the first observation, which is why
the examples below use estimates that are defined before any data, such
as $`(1 + \text{sum}) / (2 + t)`$. Or give
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)
the value to start from, as `lag(running_mean(x), default = 0.5)`. If a
process is never lagged and never read before the first observation, its
starting value plays no part.

``` r

x <- observations()
value(running_sum(x))
#> [1] 0
value(running_mean(x))
#> [1] NaN
value(product_process(combine(\(x) x, x)))
#> [1] 1
```

## Predictable means lagged

A bet on observation $`t`$ may use anything seen before it, but not
$`X_t`$ itself. On paper that reads “$`F_t`$ depends on $`X_t`$ and on
quantities with subscript $`t - 1`$”. In code it reads “everything but
the observation is wrapped in
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md)”.
**A subscript $`t - 1`$ in the mathematics is a
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md) in
the code**, and that is the one thing to check when reading a test.

Take a bet against a fair coin, $`H_0 : p = \tfrac12`$, that guesses the
chance of heads from the flips so far. With $`X_t \in \{0, 1\}`$:

``` math
\hat p_t = \frac{1 + \sum_{i \le t} X_i}{2 + t}, \qquad
F_t = \frac{\hat p_{t-1}^{\,X_t} \, (1 - \hat p_{t-1})^{1 - X_t}}{1/2}, \qquad
M_t = \prod_{i \le t} F_i
```

``` r

x     <- observations()
p_hat <- combine(\(sum, t) (1 + sum) / (2 + t), running_sum(x), counter(x))
bet   <- combine(\(x, p) ifelse(x == 1, p, 1 - p) / 0.5, x, lag(p_hat))
m     <- product_process(bet)
```

| Mathematics | Code |
|:---|:---|
| $`X_t`$ | `x` |
| $`\sum_{i \le t} X_i`$ and $`t`$ | `running_sum(x)` and `counter(x)` |
| $`\hat p_t`$ | `p_hat` |
| $`\hat p_{t-1}`$ | `lag(p_hat)` |
| $`F_t`$, a function of $`X_t`$ and $`\hat p_{t-1}`$ | `bet`, a [`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md) of `x` and `lag(p_hat)` |
| $`M_t`$ | `m` |

$`\hat p_0 = \tfrac12`$ is the starting value of `p_hat`:
[`combine()`](https://fleverest.github.io/seqan/reference/process_algebra.md)
applies `f` to the starting values of its inputs, here a sum of 0 and a
count of 0.

[`predictable()`](https://fleverest.github.io/seqan/reference/predictable.md)
checks this from how a process was built: a
[`lag()`](https://fleverest.github.io/seqan/reference/lag.process.md) is
predictable, and so is anything built only from predictable processes.
The bet itself is not, since it uses the observation.

``` r

predictable(p_hat)
#> [1] FALSE
predictable(lag(p_hat))
#> [1] TRUE
predictable(bet)
#> [1] FALSE
```

## Batches

Some factors are computed from several observations at once. The
mathematics needs one more index, $`k`$, counting batches.

- $`s_k`$ is the **size** of batch $`k`$.
- $`n_k = s_1 + \dots + s_k`$ is the observation that **completes**
  batch $`k`$, with $`n_0 = 0`$.
- $`E_k`$ is the **factor** of batch $`k`$, computed from its
  observations $`A_{n_{k-1}+1}, \dots, A_{n_k}`$.

`B <- batched(A, ...)` is the process that is the factor of a batch at
the observation that completes it, and 1 everywhere else:

``` math
B_t = \begin{cases} E_k & \text{if } t = n_k \text{ for some } k \\
1 & \text{otherwise} \end{cases}
```

With batches of ten, for instance:

| $`t`$   | 1–9 |   10    | 11–19 |   20    | 21–25 |
|:--------|:---:|:-------:|:-----:|:-------:|:-----:|
| $`B_t`$ |  1  | $`E_1`$ |   1   | $`E_2`$ |   1   |

Multiplying by 1 changes nothing, so the running product
`M <- product_process(B)` stands still while a batch fills and moves
when it completes:

``` math
M_t = \prod_{i \le t} B_i = \prod_{k \,:\, n_k \le t} E_k
```

All the work of batching happens inside
[`batched()`](https://fleverest.github.io/seqan/reference/batched.md).
It holds observations back until their batch is full, scores the batch,
and puts the result at the observation that completed it.
[`product_process()`](https://fleverest.github.io/seqan/reference/product_process.md)
only multiplies what it is given.

### Batches of a fixed size

Test $`H_0 : p = \tfrac12`$ against $`p = 0.7`$ ten flips at a time.
Every batch has $`s_k = 10`$, so $`n_k = 10k`$. With $`H_k`$ the number
of heads in batch $`k`$, the factor is the likelihood ratio of that
count:

``` math
H_k = \sum_{i = n_{k-1}+1}^{n_k} X_i, \qquad
E_k = \frac{0.7^{H_k} \; 0.3^{\,10 - H_k}}{0.5^{10}}
```

``` r

e <- function(x) {                              # x holds one batch of ten flips
  h <- sum(x)                                   # H_k
  0.7^h * 0.3^(10 - h) / 0.5^10                 # E_k
}
x <- observations()                             # X_t
b <- batched(x, e, size = 10)                   # B_t, with s_k = 10
m <- product_process(b)                         # M_t
```

Feed it 25 flips:

``` r

set.seed(1)
flips <- rbinom(25, 1, 0.7)
update(m, new_x = flips)

round(value(b, Inf), 3)                         # B_1, ..., B_25
#>  [1] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 2.277 1.000 1.000
#> [13] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 0.976 1.000 1.000 1.000 1.000
#> [25] 1.000
round(value(m, Inf), 3)                         # M_1, ..., M_25
#>  [1] 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 1.000 2.277 2.277 2.277
#> [13] 2.277 2.277 2.277 2.277 2.277 2.277 2.277 2.222 2.222 2.222 2.222 2.222
#> [25] 2.222
```

This is the table above with numbers in it: $`B_t`$ is 1 except at
$`t = 10`$ and $`t = 20`$, where it is $`E_1`$ and $`E_2`$. So
$`M_t = 1`$ for $`t < 10`$, $`M_t = E_1`$ for $`10 \le t < 20`$, and
$`M_t = E_1 E_2`$ from $`t = 20`$.

``` r

batches(b)[c("size", "n", "factor", "value")]
#>   size  n    factor    value
#> 1   10 10 2.2769317 2.276932
#> 2   10 20 0.9758279 2.221893
n_pending(b)
#> [1] 5
```

Each row of `batches(b)` is one $`k`$: its columns are $`s_k`$, $`n_k`$,
$`E_k`$ and $`M_{n_k}`$. Two batches are complete ($`n_2 = 20`$), and
`n_pending(b)` is $`t - n_2 = 5`$: flips 21 to 25 belong to a third
batch that has not been scored.

### Batches chosen as you go

Both the size and the factor of a batch may depend on what came before
it. On paper, $`s_k`$ and $`E_k`$ become functions of the past, meaning
everything up to the end of batch $`k - 1`$:

``` math
\underbrace{X_1, \dots, X_{n_{k-1}}}_{\text{scored so far}}
\qquad \text{and} \qquad
\underbrace{M_{n_{k-1}}}_{\text{product so far}}
```

As an example, keep testing $`H_0 : p = \tfrac12`$, but now:

- guess the chance of heads from the flips scored so far,
  ``` math
  \hat p_k = \frac{1 + \sum_{i \le n_{k-1}} X_i}{2 + n_{k-1}}
  ```
- take a large batch while the evidence is weak and a small one once it
  is strong,
  ``` math
  s_k = \begin{cases} 20 & \text{if } M_{n_{k-1}} < 4 \\ 5 & \text{otherwise} \end{cases}
  ```
- score the batch by the likelihood ratio of its number of heads $`H_k`$
  under that guess,
  ``` math
  E_k = \frac{\hat p_k^{\,H_k} \, (1 - \hat p_k)^{\,s_k - H_k}}{0.5^{\,s_k}}
  ```

In code this is a `conditional` function. It is called once per batch,
just before the batch begins, and is handed the past: everything up to
the end of batch $`k - 1`$, and nothing later.

``` r

choose <- function(past) {
  scored  <- outcomes(past)                                # X_1, ..., X_{n_{k-1}}
  p_hat <- (1 + sum(scored)) / (2 + length(scored))       # p-hat_k
  size  <- if (evidence(past) < 4) 20 else 5             # s_k, from M_{n_{k-1}}
  batch(
    function(x) {                                     # x holds batch k
      h <- sum(x)                                     # H_k
      p_hat^h * (1 - p_hat)^(size - h) / 0.5^size     # E_k
    },
    size = size
  )
}
x <- observations()
b <- batched(x, conditional = choose)                  # B_t
m <- product_process(b)                               # M_t
```

| Mathematics | Code, inside `choose` |
|:---|:---|
| $`X_1, \dots, X_{n_{k-1}}`$, the observations scored so far | `outcomes(past)` |
| $`n_{k-1}`$ | `length(outcomes(past))` |
| $`M_{n_{k-1}}`$, the product so far | `evidence(past)` |
| $`s_{k-1}`$, $`E_{k-1}`$ | `last_batch(past)$size`, `last_batch(past)$factor` |
| $`(E_k, s_k)`$, the choice for batch $`k`$ | the `batch(...)` returned |

Outside that function, the same objects describe where the process
stands after $`t`$ observations, of which $`K`$ batches are complete:

| Mathematics | Code |
|:---|:---|
| $`s_k, n_k, E_k, M_{n_k}`$ for $`k = 1, \dots, K`$ | the rows of `batches(b)` |
| $`t - n_K`$, observations waiting for batch $`K + 1`$ | `n_pending(b)` |
| $`s_{K+1}`$, how many observations the next factor needs | `next_batch(b)$size` |

Observations still waiting for their batch are never shown to it:
`outcomes(past)` stops at $`n_{k-1}`$. This is what makes $`s_k`$ and
$`E_k`$ depend on the past alone. `past` is not the process `b`: asking
it for [`value()`](https://fleverest.github.io/seqan/reference/value.md)
or [`n_obs()`](https://fleverest.github.io/seqan/reference/n_obs.md) is
an error, because those would tell the function about more than the
past.

``` r

set.seed(2)
flips <- rbinom(78, 1, 0.7)
update(m, new_x = flips)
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
```

The first batch has factor exactly 1: before any flips
$`\hat p_1 = \tfrac12`$, which is the null, so the bet stakes nothing.
The size follows the product: 20 flips while it is below 4 (batches 1, 2
and 5), and 5 flips when the batch before left it at 4 or more (batches
3, 4 and 6).

To see that the code computes exactly the formulas, here they are
transcribed as a plain loop over $`k`$:

``` r

M <- 1; n <- 0; path <- numeric(0)
repeat {
  p_hat <- (1 + sum(flips[seq_len(n)])) / (2 + n)     # p-hat_k
  s <- if (M < 4) 20 else 5                           # s_k
  if (n + s > length(flips)) break                    # batch k is not complete
  h <- sum(flips[(n + 1):(n + s)])                    # H_k
  E <- p_hat^h * (1 - p_hat)^(s - h) / 0.5^s          # E_k
  path <- c(path, rep(M, s - 1), M * E)               # M_t stands still, then moves
  M <- M * E; n <- n + s                              # M_{n_k} and n_k
}
path <- c(path, rep(M, length(flips) - n))            # waiting for the next batch

all.equal(path, value(m, Inf))
#> [1] TRUE
```

Plotted against $`t`$, the product is flat while a batch fills and moves
only at the observations $`n_k`$ that complete one (dashed lines). The
gaps between those lines are the sizes $`s_k`$: wide while the product
is below 4 (dotted line), narrow once it is above. The last three flips
are still waiting, so the path ends flat.

``` r

done <- batches(b)
plot(
  0:n_obs(m), c(1, value(m, Inf)), type = "s",
  xlab = "Observations, t", ylab = expression(M[t]), las = 1
)
abline(v = done$n, lty = 2, col = "grey60")           # n_k
abline(h = 4, lty = 3, col = "grey40")                # where the size changes
points(done$n, done$value, pch = 19)                  # M at n_k
axis(
  3, at = done$n, labels = paste0("n", seq_along(done$n)),
  tick = FALSE, line = -0.8, cex.axis = 0.8
)
```

![Step plot of the product against the number of flips, changing only
where batches complete](notation_files/figure-html/batch-path-1.png)

### Batches of another process

The examples above score the data themselves, `batched(x, ...)` with
`x <- observations()`. Any process $`A`$ can be scored in its place, and
nothing else changes: read $`A`$ for $`X`$ in every formula of this
section.

``` r

A <- combine(f, x)                       # A_t = f(X_t), a recoding of the data
B <- batched(A, conditional = choose)    # B_t, from batches of A
M <- product_process(B)                  # M_t
```

`value(B)` is the latest factor $`B_t`$, like the value of any process.
The product of the factors so far is `evidence(B)`, which is the same
number as `value(M)`.

## Stopping times

A stopping rule turns the path of a process into a stopping time
$`\tau`$: the first observation at which the rule fires.

| Code | Mathematics |
|:---|:---|
| `tau <- above(c)` | $`\tau = \min\{t \ge 1 : M_t \ge c\}`$ |
| `tau <- below(c)` | $`\tau = \min\{t \ge 1 : M_t \le c\}`$ |
| `tau <- after(n)` | $`\tau = n`$ |
| `tau <- tau1 | tau2` | $`\tau = \tau_1 \wedge \tau_2`$, the earlier of the two |
| `tau <- tau1 & tau2` | $`\tau = \tau_1 \vee \tau_2`$, the later of the two |
| `S <- stopped(M, stopping_time = tau)` | $`S_t = M_{t \wedge \tau}`$ |

`stopping_time(tau, M)` gives the value of $`\tau`$ for the process
$`M`$, or `NA` while it has not been reached.

Name a stopping rule `tau` in code, as the stopping time is named on
paper.

A rule does not name a process: `above(20)` is “the first time *it*
reaches 20”, and becomes a $`\tau`$ only when applied to some $`M`$. The
stopped process $`S_t = M_{t \wedge \tau}`$ follows $`M`$ up to $`\tau`$
and stays at $`M_\tau`$ from then on.

## Tests

A sequential test watches a process and decides at a stopping time:

``` r

tau  <- above(1 / alpha)
test <- sequential_test(M, reject = tau)
```

``` math
\tau = \min\{t \ge 1 : M_t \ge 1/\alpha\}, \qquad \text{reject } H_0 \text{ at } \tau
```

When $`M`$ is an e-process under $`H_0`$, Ville’s inequality gives

``` math
P_{H_0}\!\left(\tau < \infty\right) \le \alpha
```

seqan does the arithmetic and leaves that premise to you: it cannot
check that $`M`$ is an e-process.

## Complete tests

[`vignette("building-test-processes")`](https://fleverest.github.io/seqan/articles/building-test-processes.md)
puts these pieces together twice: the ALPHA martingale for sampling
without replacement, and a risk-limiting audit of a plurality election
built from several of them.
