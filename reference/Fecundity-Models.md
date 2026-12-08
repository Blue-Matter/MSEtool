# Fecundity Models

Logistic fecundity-at-age, fecundity-at-length, and fecundity-at-weight
models for use in a
[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md)
object.

## Usage

``` r
FecundityAtAge(Ages, A50, A50_95, MaxFec)

FecundityAtLength(Length, L50, L50_95, MaxFec)

FecundityAtWeight(Weight, W50, W50_95, MaxFec)

FecundityModels(full = TRUE, print = TRUE)

FecundityModelsLength(full = TRUE, print = TRUE)

FecundityModelsAge(full = TRUE, print = TRUE)

FecundityModelsWeight(full = TRUE, print = TRUE)
```

## Arguments

- Ages:

  numeric vector of age classes (for age-based models)

- A50:

  age at 50% maximum fecundity (Logistic-at-Age)

- A50_95:

  interval between `A50` and age at 95% maximum fecundity
  (Logistic-at-Age)

- MaxFec:

  Numeric. Maximum (asymptotic) fecundity. Used as the upper asymptote
  of the logistic curve.

- Length:

  numeric vector of length classes (for length-based models)

- L50:

  length at 50% maximum fecundity (Logistic-at-Length)

- L50_95:

  interval between `L50` length at 95% maximum fecundity
  (Logistic-at-Length)

- Weight:

  numeric vector of weight classes (for weight-based models)

- W50:

  weight at 50% maximum fecundity (Logistic-at-Weight)

- W50_95:

  weight at 95% maximum fecundity (Logistic-at-Weight)

- full:

  Logical. Provide a complete table (TRUE) or just the model names
  (FALSE)?

- print:

  Logical. Print out the results (TRUE) or just return the data.frame
  (FALSE)?

## Value

- `FecundityAtAge()`, `FecundityAtLength()`, `FecundityAtWeight()`: a
  numeric vector of fecundity values at each age, length, or weight
  class respectively.

- `FecundityModels()`, `FecundityModelsAge()`,
  `FecundityModelsLength()`, `FecundityModelsWeight()`: invisibly
  returns a data frame (if `full = TRUE`) or character vector (if
  `full = FALSE`) of available models. Prints to console if
  `print = TRUE`.

Prints to console and invisible data.frame or model names

## Details

All fecundity models use a logistic 50/95 parameterisation:

\$\$F(x) = \frac{\texttt{MaxFec}}{1 + \exp\left(-\ln(19) \cdot \frac{x -
x\_{50}}{x\_{95} - x\_{50}}\right)}\$\$

where \\x\_{95} = x\_{50} + x\_{50\\95}\\.

The available model functions are:

- `FecundityAtAge()`: logistic fecundity as a function of age.

- `FecundityAtLength()`: logistic fecundity as a function of length.

- `FecundityAtWeight()`: logistic fecundity as a function of weight.

The `FecundityModels*` functions list available models:

- `FecundityModels()`: all fecundity models.

- `FecundityModelsAge()`: fecundity-at-age models only.

- `FecundityModelsLength()`: fecundity-at-length models only.

- `FecundityModelsWeight()`: fecundity-at-weight models only.

## See also

[`Fecundity()`](https://msetool.openmse.com/reference/Fecundity.md),
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md),
[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md)

openMSE Technical Manual:
[Fecundity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-fecundity)

## Examples

``` r
Ages <- 0:15
Length <- seq(10, 100, 10)
Weight <- seq(1, 50, 5)

F_age <- FecundityAtAge(Ages, A50 = 5, A50_95 = 3, MaxFec=1e6)

F_length <- FecundityAtLength(Length, L50 = 50, L50_95 = 20, MaxFec=1e6)

F_weight <- FecundityAtWeight(Weight, W50 = 20, W50_95 = 15, MaxFec=1e6)


plot(Ages, F_age, type = "l", lwd = 2,
     xlab = "Age (years)", ylab = "Fecundity", 
     main = "Fecundity-at-Age")


plot(Length, F_length, type = "l", lwd = 2,
     xlab = "Length", ylab = "Fecundity", 
     main = "Fecundity-at-Length")


plot(Weight, F_weight, type = "l", lwd = 2, 
     xlab = "Weight", ylab = "Fecundity", 
     main = "Fecundity-at-Weight")
```
