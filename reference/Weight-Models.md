# Weight-at-Age and Weight-at-Length Models

Allometric weight models used to compute weight at age or at length.

## Usage

``` r
WeightatAge(Ages, a, b)

WeightatLength(Length, Alpha, Beta)

WeightatMeanLength(Length, alpha, beta)

WeightModels(full = TRUE, print = TRUE)
```

## Arguments

- Ages:

  numeric vector of age classes (for Weight-at-Age)

- a:

  scaling parameter for Weight-at-Age in units of
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md).

- b:

  exponent for Weight-at-Age. Typically around 3.

- Length:

  numeric vector of length classes for `WeightatLength` or a mean
  length-at-age schedule for `WeightatMeanLength`

- Alpha:

  scaling parameter for Weight-at-Length in units of
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md).

- Beta:

  exponent for Weight-at-Length. Typically around 3.

- alpha:

  scaling parameter for Weight-at-Mean-Length in units of
  [`Weight()`](https://msetool.openmse.com/reference/Weight.md).

- beta:

  exponent for Weight-at-Mean-Length. Typically around 3.

- full:

  logical; provide a complete table of models (TRUE) or just model names
  (FALSE)

- print:

  logical; print results (TRUE) or return data frame invisibly (FALSE)

  `WeightModels()` prints the list of available weight models.

## Value

Each function returns a numeric vector of expected weights for each age
or length. `WeightModels()` invisibly returns a data frame describing
available models.

## Details

Models are identified internally by matching the names in `Pars`.
`WeightatMeanLength` returns weight-at-age corresponding to the mean
length at each age, while `WeightatLength` returns weight-at-length for
the supplied length classes.

- **Weight-at-Age**: \$\$W(a) = a \cdot Age^b\$\$

- **Weight-at-Length**: \$\$W(L) = \alpha \cdot L^\beta\$\$

- **Weight-at-Mean-Length**: \$\$W(L\_{mean}) = \alpha\_{mean} \cdot
  L\_{mean}^{\beta\_{mean}}\$\$, returning weight-at-age

at-length schedules (except from `WeightatMeanLength`) are converted
internally to at-age using the age-length key respectively.

## See also

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md)

openMSE Technical Manual:
[Weight-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-waa)

## Examples

``` r
Ages <- 0:10
MeanLength <- vonBert(Ages, 100, 0.2)
Length <- seq(10, 100, 10)

W_age <- WeightatAge(Ages, a = 59.56, b = 2)
W_mean <- WeightatMeanLength(MeanLength, alpha = 0.01, beta = 3)
W_length <- WeightatLength(Length, Alpha = 0.0001, Beta = 3)

df <- data.frame(
  Age = Ages,
  W_age = W_age,
  W_mean = W_mean
)

# Plot Weight-at-Age and Weight-at-Mean-Length
matplot(df$Age, df[,-1], type = "l", lty = 1, lwd = 2,
        col = c("blue", "purple"), xlab = "Age (years)", ylab = "Weight",
        main = "Weight-at-Age Models")
legend("topleft", legend = colnames(df)[-1], col = c("blue", "purple"), lty = 1, lwd = 2)


# Plot Weight-at-Length
plot(Length, W_length, type = "l", lwd = 2, col = "red",
     xlab = "Length", ylab = "Weight", main = "Weight-at-Length Model")
```
