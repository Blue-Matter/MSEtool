# Selectivity Models

Logistic, knife-edge, and double-normal selectivity-at-age,
selectivity-at-length, and selectivity-at-weight models for use in a
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md)
object.

## Usage

``` r
SelectivityAtAge(Ages, SA50, SA50_95)

SelectivityKnifeEdgeAge(Ages, SA)

SelectivityAtLength(Length, SL50, SL50_95)

SelectivityKnifeEdgeLength(Length, SL)

SelectivityAtWeight(Weight, SW50, SW50_95)

DoubleNormal(Length, L5, LFS, Vmaxlen = 1)

DoubleNormalWeight(Weight, W5, WFS, Vmaxweight = 1)

SelectivityModels(full = TRUE, print = TRUE)

SelectivityModelsLength(full = TRUE, print = TRUE)

SelectivityModelsAge(full = TRUE, print = TRUE)

SelectivityModelsWeight(full = TRUE, print = TRUE)
```

## Arguments

- Ages:

  Numeric vector of age classes.

- SA50:

  Numeric. Age at 50% selectivity (logistic-at-age).

- SA50_95:

  Numeric. Interval between `SA50` and age at 95% selectivity
  (logistic-at-age).

- SA:

  Numeric. Knife-edge age threshold; fish at or above this age are fully
  selected.

- Length:

  Numeric vector of length classes.

- SL50:

  Numeric. Length at 50% selectivity (logistic-at-length).

- SL50_95:

  Numeric. Interval between `SL50` and length at 95% selectivity
  (logistic-at-length).

- SL:

  Numeric. Knife-edge length threshold; fish at or above this length are
  fully selected.

- Weight:

  Numeric vector of weight classes.

- SW50:

  Numeric. Weight at 50% selectivity (logistic-at-weight).

- SW50_95:

  Numeric. Interval between `SW50` and weight at 95% selectivity
  (logistic-at-weight).

- L5:

  Numeric. Length at 5% selectivity (double-normal).

- LFS:

  Numeric. Length at full selectivity (double-normal).

- Vmaxlen:

  Numeric. Selectivity at `max(Length)` (double-normal). Default `1`
  (asymptotic). Values less than 1 produce a dome-shaped selectivity
  curve.

- W5:

  Numeric. Weight at 5% selectivity (double-normal).

- WFS:

  Numeric. Weight at full selectivity (double-normal).

- Vmaxweight:

  Numeric. Selectivity at `max(Weight)` (double-normal). Default `1`
  (asymptotic). Values less than 1 produce a dome-shaped selectivity
  curve.

- full:

  Logical. If `TRUE` (default), returns a complete table of available
  models. If `FALSE`, returns model names only.

- print:

  Logical. If `TRUE` (default), prints results to the console. If
  `FALSE`, returns the data frame invisibly without printing.

## Value

- `SelectivityAtAge()`, `SelectivityKnifeEdgeAge()`,
  `SelectivityAtLength()`, `SelectivityKnifeEdgeLength()`,
  `SelectivityAtWeight()`, `DoubleNormal()`, `DoubleNormalWeight()`: a
  numeric vector of selectivity values (0–1) at each age, length, or
  weight class respectively.

- `SelectivityModels()`, `SelectivityModelsAge()`,
  `SelectivityModelsLength()`, `SelectivityModelsWeight()`: invisibly
  returns a data frame (if `full = TRUE`) or character vector (if
  `full = FALSE`) of available models. Prints to console if
  `print = TRUE`.

## Details

Three families of selectivity model are available:

- **Logistic**: a standard increasing selectivity curve parameterised by
  the 50% and 95% selectivity points: \$\$S(x) = \frac{1}{1 +
  \exp\left(-\ln(19) \cdot \frac{x - x\_{50}}{x\_{95} -
  x\_{50}}\right)}\$\$

- **Knife-edge**: full selectivity at or above a threshold, zero below:
  \$\$S(x) = \begin{cases} 0 & x \< x_t \\ 1 & x \geq x_t
  \end{cases}\$\$

- **Double-normal**: a combination of ascending and descending
  half-normal curves, producing either asymptotic (`Vmaxlen = 1`) or
  dome-shaped (`Vmaxlen < 1`) selectivity.

At-length and at-weight schedules are converted internally to at-age
using the age-length key and age-weight key respectively.

The available model functions are:

- `SelectivityAtAge()`: logistic selectivity-at-age.

- `SelectivityKnifeEdgeAge()`: knife-edge selectivity-at-age.

- `SelectivityAtLength()`: logistic selectivity-at-length.

- `SelectivityKnifeEdgeLength()`: knife-edge selectivity-at-length.

- `SelectivityAtWeight()`: logistic selectivity-at-weight.

- `DoubleNormal()`: double-normal selectivity-at-length.

- `DoubleNormalWeight()`: double-normal selectivity-at-weight.

The `SelectivityModels*` functions list available models:

- `SelectivityModels()`: all selectivity models.

- `SelectivityModelsAge()`: selectivity-at-age models only.

- `SelectivityModelsLength()`: selectivity-at-length models only.

- `SelectivityModelsWeight()`: selectivity-at-weight models only.

## See also

[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)

openMSE Technical Manual:
[Selectivity](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-selectivity)

## Examples

``` r

ages   <- 0:10
lengths <- seq(0, 100, by = 1)
weights <- seq(0.1, 10, by = 0.5)

# ---- Logistic Selectivity ----
sel_age_log   <- SelectivityAtAge(ages, SA50 = 3, SA50_95 = 2)
sel_length_log <- SelectivityAtLength(lengths, SL50 = 40, SL50_95 = 10)
sel_weight_log <- SelectivityAtWeight(weights, SW50 = 5, SW50_95 = 2)

# ---- Knife-Edge Selectivity ----
sel_age_ke    <- SelectivityKnifeEdgeAge(ages, SA = 4)
sel_length_ke <- SelectivityKnifeEdgeLength(lengths, SL = 50)


# ---- Double-Normal Selectivity ----
sel_dn_length <- DoubleNormal(lengths, L5 = 20, LFS = 50, Vmaxlen = 0.8)
sel_dn_weight <- DoubleNormalWeight(weights, W5 = 1, WFS = 5, Vmaxweight = 0.8)


# ---- Plots ----
# Age-based
plot(ages, sel_age_log, type='l', lwd=2, col='blue', ylim=c(0,1),
     main='Selectivity-at-Age', xlab='Age', ylab='Selectivity')
lines(ages, sel_age_ke, type='s', lwd=2, col='red')
legend("bottomright", legend=c("Logistic","Knife-Edge"), col=c("blue","red"), lwd=2)


# Length-based
plot(lengths, sel_length_log, type='l', lwd=2, col='blue', ylim=c(0,1),
     main='Selectivity-at-Length', xlab='Length', ylab='Selectivity')
lines(lengths, sel_length_ke, type='s', lwd=2, col='red')
lines(lengths, sel_dn_length, lwd=2, col='green')
legend("bottomright", legend=c("Logistic","Knife-Edge","Double-Normal"),
       col=c("blue","red","green"), lwd=2)


# Weight-based
plot(weights, sel_weight_log, type='l', lwd=2, col='blue', ylim=c(0,1),
     main='Selectivity-at-Weight', xlab='Weight', ylab='Selectivity')
lines(weights, sel_dn_weight, lwd=2, col='green')
legend("bottomright", legend=c("Logistic","Double-Normal"),
       col=c("blue","green"), lwd=2)
```
