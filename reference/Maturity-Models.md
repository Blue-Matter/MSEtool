# Maturity Models: Age, Length, and Weight

Logistic maturity models

## Usage

``` r
MaturityModelsWeight(full = TRUE, print = TRUE)

MaturityAtAge(Ages, A50, A50_95)

MaturityAtLength(Length, L50, L50_95)

MaturityAtWeight(Weight, W50, W50_95)

MaturityModels(full = TRUE, print = TRUE)

MaturityModelsLength(full = TRUE, print = TRUE)

MaturityModelsAge(full = TRUE, print = TRUE)
```

## Arguments

- full:

  Logical. Provide a complete table (TRUE) or just the model names
  (FALSE)?

- print:

  Logical. Print out the results (TRUE) or just return the data.frame
  (FALSE)?

- Ages:

  numeric vector of age classes (for age-based models)

- A50:

  age at 50% maturity (Logistic-at-Age)

- A50_95:

  interval between `A50` and age at 95% maturity (Logistic-at-Age)

- Length:

  numeric vector of length classes (for length-based models)

- L50:

  length at 50% maturity (Logistic-at-Length)

- L50_95:

  interval between `L50` length at 95% maturity (Logistic-at-Length)

- Weight:

  numeric vector of weight classes (for weight-based models)

- W50:

  weight at 50% maturity (Logistic-at-Weight)

- W50_95:

  interval between `W50` weight at 95% maturity (Logistic-at-Weight)

## Value

Each function returns a numeric vector of proportion mature at each age,
length, or weight. `MaturityModels()` invisibly returns a data frame
describing available models.

Prints to console and invisible data.frame or model names

## Details

Logistic models produce standard increasing maturity curves.

- Age-based models return proportion mature by age.

- Length-based models return proportion mature by length.

- Weight-based models return proportion mature by weight.

All maturity models use a logistic 50/95 parameterization:

\$\$M(x) = \frac{1}{1 + \exp\left(-\ln(19) \cdot \frac{x -
x\_{50}}{x\_{95} - x\_{50}}\right)}\$\$

at-length and at-weight schedules are converted internally to at-age
using the age-length age-weight key respectively.

## See also

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Maturity()`](https://msetool.openmse.com/reference/Maturity.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md)

openMSE Technical Manual:
[Maturity-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-maturity)

## Examples

``` r
Ages <- 0:15
Length <- seq(10, 100, 10)
Weight <- seq(1, 50, 5)

M_age <- MaturityAtAge(Ages, A50 = 5, A50_95 = 3)

M_length <- MaturityAtLength(Length, L50 = 50, L50_95 = 20)

M_weight <- MaturityAtWeight(Weight, W50 = 20, W50_95 = 15)


plot(Ages, M_age, type = "l", lwd = 2,
     xlab = "Age (years)", ylab = "Proportion Mature", 
     main = "Maturity-at-Age")


plot(Length, M_length, type = "l", lwd = 2, 
     xlab = "Length", ylab = "Proportion Mature", 
     main = "Maturity-at-Length")


plot(Weight, M_weight, type = "l", lwd = 2,
     xlab = "Weight", ylab = "Proportion Mature", 
     main = "Maturity-at-Weight")
```
