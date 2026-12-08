# Logit and Inverse Logit (Sigmoid) Functions

`logit()` transforms a probability to the log-odds scale. `ilogit()` is
its inverse — the sigmoid function — mapping any real number back to
\[0, 1\].

## Usage

``` r
logit(p)

ilogit(x)
```

## Arguments

- p:

  A numeric vector of probabilities. Values must be in the open interval
  (0, 1); `NaN` is returned for values outside this range.

- x:

  A numeric vector of real-valued log-odds.

## Value

- `logit(p)` returns a numeric vector of log-odds in (-Inf, Inf).

- `ilogit(x)` returns a numeric vector of probabilities in (0, 1).

## Details

The two functions are mutual inverses:

\$\$\text{logit}(p) = \log\\\left(\frac{p}{1-p}\right)\$\$
\$\$\text{ilogit}(x) = \frac{1}{1 + e^{-x}}\$\$

so that `ilogit(logit(p)) == p` and `logit(ilogit(x)) == x` (up to
floating-point precision).

## Examples

``` r
logit(0.5)   # 0
#> [1] 0
logit(0.9)   # ~2.197
#> [1] 2.197225

ilogit(0)    # 0.5
#> [1] 0.5
ilogit(2)    # ~0.880
#> [1] 0.8807971

# Round-trip
p <- c(0.1, 0.5, 0.9)
all.equal(p, ilogit(logit(p)))  # TRUE
#> [1] TRUE
```
