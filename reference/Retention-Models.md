# Retention Models

Logistic, knife-edge, and double-normal retention-at-age,
retention-at-length, and retention-at-weight models for use in a
[`Retention()`](https://msetool.openmse.com/reference/Retention.md)
object.

## Usage

``` r
RetentionAtAge(Ages, RA50, RA50_95, MaxRet = 1)

RetentionKnifeEdgeAge(Ages, RA)

RetentionAtLength(Length, RL50, RL50_95, MaxRet = 1)

RetentionKnifeEdgeLength(Length, RL)

RetentionAtWeight(Weight, RW50, RW50_95, MaxRet = 1)

DoubleNormalRetention(Length, LR5, LFR, Rmaxlen = 1)

DoubleNormalRetentionWeight(Weight, WR5, WFR, Rmaxweight = 1)

RetentionModels(full = TRUE, print = TRUE)

RetentionModelsLength(full = TRUE, print = TRUE)

RetentionModelsAge(full = TRUE, print = TRUE)

RetentionModelsWeight(full = TRUE, print = TRUE)
```

## Arguments

- Ages:

  Numeric vector of age classes.

- RA50:

  Numeric. Age at 50% retention (logistic-at-age).

- RA50_95:

  Numeric. Interval between `RA50` and age at 95% retention
  (logistic-at-age).

- MaxRet:

  Numeric. Maximum (asymptotic) retention. Default `1` (full retention).
  Values less than 1 produce a dome-shaped or partially selective
  retention curve.

- RA:

  Numeric. Knife-edge age threshold; fish at or above this age are fully
  retained.

- Length:

  Numeric vector of length classes.

- RL50:

  Numeric. Length at 50% retention (logistic-at-length).

- RL50_95:

  Numeric. Interval between `RL50` and length at 95% retention
  (logistic-at-length).

- RL:

  Numeric. Knife-edge length threshold; fish at or above this length are
  fully retained.

- Weight:

  Numeric vector of weight classes.

- RW50:

  Numeric. Weight at 50% retention (logistic-at-weight).

- RW50_95:

  Numeric. Interval between `RW50` and weight at 95% retention
  (logistic-at-weight).

- LR5:

  Numeric. Length at 5% retention (double-normal).

- LFR:

  Numeric. Length at full retention (double-normal).

- Rmaxlen:

  Numeric. Retention at `max(Length)` (double-normal). Default `1`
  (asymptotic). Values less than 1 produce a dome-shaped retention
  curve.

- WR5:

  Numeric. Weight at 5% retention (double-normal).

- WFR:

  Numeric. Weight at full retention (double-normal).

- Rmaxweight:

  Numeric. Retention at `max(Weight)` (double-normal). Default `1`
  (asymptotic). Values less than 1 produce a dome-shaped retention
  curve.

- full:

  Logical. If `TRUE` (default), returns a complete table of available
  models. If `FALSE`, returns model names only.

- print:

  Logical. If `TRUE` (default), prints results to the console. If
  `FALSE`, returns the data frame invisibly without printing.

## Value

- `RetentionAtAge()`, `RetentionKnifeEdgeAge()`, `RetentionAtLength()`,
  `RetentionKnifeEdgeLength()`, `RetentionAtWeight()`,
  `DoubleNormalRetention()`, `DoubleNormalRetentionWeight()`: a numeric
  vector of retention values (0–1) at each age, length, or weight class
  respectively.

- `RetentionModels()`, `RetentionModelsAge()`,
  `RetentionModelsLength()`, `RetentionModelsWeight()`: invisibly
  returns a data frame (if `full = TRUE`) or character vector (if
  `full = FALSE`) of available models. Prints to console if
  `print = TRUE`.

## Details

Three families of retention model are available:

- **Logistic**: a standard increasing retention curve parameterised by
  the 50% and 95% retention points, with asymptote `MaxRet`: \$\$R(x) =
  \frac{\texttt{MaxRet}}{1 + \exp\left(-\ln(19) \cdot \frac{x -
  x\_{50}}{x\_{95} - x\_{50}}\right)}\$\$

- **Knife-edge**: full retention at or above a threshold, zero below:
  \$\$R(x) = \begin{cases} 0 & x \< x_t \\ 1 & x \geq x_t
  \end{cases}\$\$

- **Double-normal**: a combination of ascending and descending
  half-normal curves, producing either asymptotic (`Rmaxlen = 1`) or
  dome-shaped (`Rmaxlen < 1`) retention.

At-length and at-weight schedules are converted internally to at-age
using the age-length key and age-weight key respectively.

The available model functions are:

- `RetentionAtAge()`: logistic retention-at-age.

- `RetentionKnifeEdgeAge()`: knife-edge retention-at-age.

- `RetentionAtLength()`: logistic retention-at-length.

- `RetentionKnifeEdgeLength()`: knife-edge retention-at-length.

- `RetentionAtWeight()`: logistic retention-at-weight.

- `DoubleNormalRetention()`: double-normal retention-at-length.

- `DoubleNormalRetentionWeight()`: double-normal retention-at-weight.

The `RetentionModels*` functions list available models:

- `RetentionModels()`: all retention models.

- `RetentionModelsAge()`: retention-at-age models only.

- `RetentionModelsLength()`: retention-at-length models only.

- `RetentionModelsWeight()`: retention-at-weight models only.

## See also

[`Retention()`](https://msetool.openmse.com/reference/Retention.md),
[`Selectivity()`](https://msetool.openmse.com/reference/Selectivity.md),
[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Weight()`](https://msetool.openmse.com/reference/Weight.md),
[`Fleet()`](https://msetool.openmse.com/reference/Fleet.md)

openMSE Technical Manual:
[Retention](https://docs.openmse.com/tech-fleet-schedules.html#sec-tech-retention)

## Examples

``` r

ages   <- 0:10
lengths <- seq(0, 100, by = 1)
weights <- seq(0.1, 10, by = 0.5)

# ---- Logistic Retention ----
ret_age_log   <- RetentionAtAge(ages, RA50 = 3, RA50_95 = 2)
ret_length_log <- RetentionAtLength(lengths, RL50 = 40, RL50_95 = 10)
ret_weight_log <- RetentionAtWeight(weights, RW50 = 5, RW50_95 = 2)

# ---- Knife-Edge Retention ----
ret_age_ke    <- RetentionKnifeEdgeAge(ages, RA = 4)
ret_length_ke <- RetentionKnifeEdgeLength(lengths, RL = 50)

# ---- Double-Normal Retention ----
ret_dn_length <- DoubleNormalRetention(lengths, LR5 = 20, LFR = 50, Rmaxlen = 0.8)
ret_dn_weight <- DoubleNormalRetentionWeight(weights, WR5 = 1, WFR = 5, Rmaxweight = 0.8)


# ---- Plots ----
# Age-based
plot(ages, ret_age_log, type='l', lwd=2, col='blue', ylim=c(0,1),
     main='Retention-at-Age', xlab='Age', ylab='Retention')
lines(ages, ret_age_ke, type='s', lwd=2, col='red')
legend("bottomright", legend=c("Logistic","Knife-Edge"), col=c("blue","red"), lwd=2)


# Length-based
plot(lengths, ret_length_log, type='l', lwd=2, col='blue', ylim=c(0,1),
     main='Retention-at-Length', xlab='Length', ylab='Retention')
lines(lengths, ret_length_ke, type='s', lwd=2, col='red')
lines(lengths, ret_dn_length, lwd=2, col='green')
legend("bottomright", legend=c("Logistic","Knife-Edge","Double-Normal"),
       col=c("blue","red","green"), lwd=2)


# Weight-based
plot(weights, ret_weight_log, type='l', lwd=2, col='blue', ylim=c(0,1),
     main='Retention-at-Weight', xlab='Weight', ylab='Retention')
lines(weights, ret_dn_weight, lwd=2, col='green')
legend("bottomright", legend=c("Logistic","Double-Normal"),
       col=c("blue","green"), lwd=2)
```
