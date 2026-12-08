# Natural Mortality Models

Natural mortality models for age, length, and weight.

## Usage

``` r
MortalityAtAge(Ages, M)

LorenzenMortalityLength(Length, Mref, Lref, c = -0.288)

LorenzenMortalityWeight(Weight, Mref, Wref, c = -0.288)

NaturalMortalityModels(full = TRUE, print = TRUE)
```

## Arguments

- Ages:

  numeric vector of age classes

- M:

  natural mortality rate. Recycled if not `length(Ages)`

- Length:

  numeric vector of length classes

- Mref:

  reference mortality

- Lref:

  reference length for Lorenzen M-at-length

- c:

  exponent for Lorenzen models (default -0.288)

- Weight:

  numeric vector of weight classes

- Wref:

  reference weight for Lorenzen M-at-weight

- full:

  logical; provide a complete table of models (TRUE) or just model names
  (FALSE)

- print:

  logical; print results (TRUE) or return data frame invisibly (FALSE)

## Value

Numeric vector of natural mortality at each age, length, or weight.
`NaturalMortalityModels()` invisibly returns a data frame describing
available models.

## Details

at-length and at-weight schedules are converted internally to at-age
using the age-length age-weight key respectively.

- **M-at-age**: \$\$M(a) = M\$\$

- **Lorenzen M-at-length**: \$\$M(L) = M\_{ref} \cdot
  \left(\frac{L}{L\_{ref}}\right)^{-0.288}\$\$

- **Lorenzen M-at-weight**: \$\$M(W) = M\_{ref} \cdot
  \left(\frac{W}{W\_{ref}}\right)^{-0.288}\$\$

`NaturalMortalityModels()` prints a list of available models.

## See also

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md)

openMSE Technical Manual: [Natural
Mortality](https://docs.openmse.com/tech-life-history.html#sec-tech-m)

## Examples

``` r
Ages <- 0:15
Length <- seq(10, 100, 10)
Weight <- seq(1, 50, 5)

M_age <- MortalityAtAge(Ages, M = 0.2)

M_length_lor <- LorenzenMortalityLength(Length, Mref = 0.3, Lref = 50)

M_weight_lor <- LorenzenMortalityWeight(Weight, Mref = 0.3, Wref = 20)

# Plot M-at-age
plot(Ages, M_age, type = "l", lwd = 2, col = "blue", 
     xlab = "Age", ylab = "M", main = "Constant M-at-Age",
     ylim=c(0,0.25))


# Plot M-at-length
plot(Length, M_length_lor, type = "l", lwd = 2, col = "green", 
     xlab = "Length", ylab = "M", main = "Lorenzen M-at-Length",
     ylim=c(0, 0.5))


# Plot M-at-weight
plot(Weight, M_weight_lor, type = "l", lwd = 2, col = "purple", 
     xlab = "Weight", ylab = "M", main = "Lorenzen M-at-Weight", 
     ylim=c(0,0.8))
```
