# Calculate an Age-Size Key

Generates an Age-Size key given mean and standard deviation of
size-at-age. The size-at-age can be normally or log-normally
distributed. By default the distribution is truncated at 2 standard
deviations.

## Usage

``` r
CalcAgeSizeKey(
  MeanAtAge,
  CVatAge,
  Classes,
  TruncSD = 2,
  Dist = c("normal", "lognormal"),
  silent = FALSE
)
```

## Arguments

- MeanAtAge:

  Numeric vector, matrix, or 3D array of mean size-at-age, or a
  [`Length()`](https://msetool.openmse.com/reference/Length.md) object.

- CVatAge:

  Numeric vector, matrix, or 3D array of coefficient of variation (CV)
  at age. Same structure as `MeanAtAge`.

- Classes:

  Numeric vector of lower bounds of size classes. Must be strictly
  increasing and non-negative. Bins need not be equal width.

- TruncSD:

  Numeric value for the number of standard deviations at which the
  distribution is truncated.

- Dist:

  Character string, either `"normal"` or `"lognormal"` indicating the
  distribution of size-at-age.

- silent:

  Logical; if `TRUE`, suppress progress bar.

## Value

A 4D array with dimensions `Sim`, `Age`, `Class`, and `Year`.

## Details

Each bin `k` spans `[Classes[k], Classes[k+1])`. The final bin captures
all probability above `Classes[nClass]`. Bins need not be equal width.

## See also

openMSE Technical Manual: [Age-Length and Age-Weight
Keys](https://docs.openmse.com/tech-life-history.html#sec-tech-alk)

## Examples

``` r

nSim <- 5
nAge <- 15
nYear <- 2
ages <- 0:(nAge-1)
years <- 2001:2002

TruncSD <- 2
Dist <- 'normal'

set.seed(123)
Linf <- runif(nSim, min = 150, max = 200)
K <- 0.3      
t0 <- 0   

MeanAtAge <- array(0, 
                   dim = c(nSim, nAge, nYear),
                   dimnames = list(Sim = 1:nSim, Age = ages, Year = years))

for (sim in 1:nSim) {
  for (yr in 1:nYear) {
    MeanAtAge[sim, , yr] <- Linf[sim] * (1 - exp(-K * (ages - t0)))
  }
}

# Coefficient of variation (CV)
CVatAge <- array(0.1, dim = dim(MeanAtAge), dimnames = dimnames(MeanAtAge))

# Define size classes
SDatAge <- MeanAtAge * CVatAge
class_min <- floor(min(MeanAtAge - TruncSD * SDatAge))
class_max <- ceiling(max(MeanAtAge + TruncSD * SDatAge))

Classes <- seq(class_min, class_max, by = 10)


# Calculate Age-Size Key
ASK <- CalcAgeSizeKey(
  MeanAtAge = MeanAtAge,
  CVatAge = CVatAge,
  Classes = Classes,
  TruncSD = TruncSD,
  Dist = Dist
)

Dim(ASK)
#>   Sim   Age Class  Year 
#>     5    15    24     2 


# Inspect first simulation, first year
ASK[1,,,1]
#>     Class
#> Age  0 10 20        30        40          50        60         70        80
#>   0  1  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   1  0  0  0 0.2595908 0.7209926 0.019416608 0.0000000 0.00000000 0.0000000
#>   2  0  0  0 0.0000000 0.0000000 0.005568439 0.2714487 0.52078597 0.2021969
#>   3  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.01390288 0.1922772
#>   4  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   5  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   6  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   7  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   8  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   9  0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   10 0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   11 0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   12 0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   13 0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>   14 0  0  0 0.0000000 0.0000000 0.000000000 0.0000000 0.00000000 0.0000000
#>     Class
#> Age          90          100         110         120        130       140
#>   0  0.00000000 0.0000000000 0.000000000 0.000000000 0.00000000 0.0000000
#>   1  0.00000000 0.0000000000 0.000000000 0.000000000 0.00000000 0.0000000
#>   2  0.00000000 0.0000000000 0.000000000 0.000000000 0.00000000 0.0000000
#>   3  0.39780872 0.3141595869 0.081851591 0.000000000 0.00000000 0.0000000
#>   4  0.07858497 0.2494207820 0.352665734 0.244810383 0.07451813 0.0000000
#>   5  0.00000000 0.0629688904 0.199459710 0.312412423 0.27325107 0.1334282
#>   6  0.00000000 0.0009821941 0.085085664 0.204077760 0.29434370 0.2554028
#>   7  0.00000000 0.0000000000 0.024748898 0.120734820 0.23314263 0.2836795
#>   8  0.00000000 0.0000000000 0.001661143 0.075486401 0.17481296 0.2629475
#>   9  0.00000000 0.0000000000 0.000000000 0.043267013 0.13436041 0.2322647
#>   10 0.00000000 0.0000000000 0.000000000 0.025159335 0.10805685 0.2052599
#>   11 0.00000000 0.0000000000 0.000000000 0.014762991 0.09094717 0.1844349
#>   12 0.00000000 0.0000000000 0.000000000 0.008425171 0.07960959 0.1690694
#>   13 0.00000000 0.0000000000 0.000000000 0.004373339 0.07193271 0.1578898
#>   14 0.00000000 0.0000000000 0.000000000 0.001686100 0.06663134 0.1497765
#>     Class
#> Age         150        160        170        180         190 200 210 220 230
#>   0  0.00000000 0.00000000 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   1  0.00000000 0.00000000 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   2  0.00000000 0.00000000 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   3  0.00000000 0.00000000 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   4  0.00000000 0.00000000 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   5  0.01847974 0.00000000 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   6  0.13330095 0.02680693 0.00000000 0.00000000 0.000000000   0   0   0   0
#>   7  0.21753473 0.10510404 0.01505534 0.00000000 0.000000000   0   0   0   0
#>   8  0.25697066 0.16315851 0.06496282 0.00000000 0.000000000   0   0   0   0
#>   9  0.26630487 0.20253325 0.10215517 0.01911457 0.000000000   0   0   0   0
#>   10 0.26234486 0.22564067 0.13058752 0.04295083 0.000000000   0   0   0   0
#>   11 0.25422779 0.23823266 0.15176203 0.06563250 0.000000000   0   0   0   0
#>   12 0.24583843 0.24479296 0.16692120 0.07793035 0.007412927   0   0   0   0
#>   13 0.23853420 0.24808429 0.17762659 0.08754051 0.014018546   0   0   0   0
#>   14 0.23261559 0.24966076 0.18517909 0.09490848 0.019542193   0   0   0   0
```
