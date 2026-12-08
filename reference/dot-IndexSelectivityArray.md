# Coerce a user-supplied index selectivity to a named array

Coerce a user-supplied index selectivity to a named array

## Usage

``` r
.IndexSelectivityArray(
  sel,
  AgeClasses,
  Index = NULL,
  Stock = NULL,
  Years = NULL
)
```

## Arguments

- sel:

  Numeric vector (named by age, or unnamed of length
  `length(AgeClasses)`) or array with named dimnames including `Age`,
  and optionally `Sim`, `Year`, and `Area`.

- AgeClasses:

  Age classes of the stock.

- Index, Stock:

  Index and stock names, for error messages.

- Years:

  Model years, used to label the `Year` dimension of an unnamed array.

## Value

An array with an `Age` dimension ordered as `AgeClasses`.
