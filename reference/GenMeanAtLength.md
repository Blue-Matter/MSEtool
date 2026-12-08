# Generate Mean-at-Age, Length, or Weight Arrays

These functions generate simulated "mean at" arrays using a model and
parameters.

## Usage

``` r
GenMeanAtAge(Model, Pars, Ages)

GenMeanAtLength(Model, Pars, Length)

GenMeanAtWeight(Model, Pars, Weight)
```

## Arguments

- Model:

  A character string naming a built-in model or a valid R function.

- Pars:

  A named `list` of parameters for the model.

- Ages:

  Numeric vector of age classes (for `GenMeanAtAge`).

- Length:

  Numeric vector of length classes (for `GenMeanAtLength`).

- Weight:

  Numeric vector of weight classes (for `GenMeanAtWeight`).

## Value

A numeric array with dimensions: `Sim`, `Age/Class`, `Year`, and
sometimes `Area`.

## See also

[`LengthModels()`](https://msetool.openmse.com/reference/Length-at-Age-Models.md),
[`WeightModels()`](https://msetool.openmse.com/reference/Weight-Models.md),
[`NaturalMortalityModels()`](https://msetool.openmse.com/reference/NaturalMortality-Models.md),
[MaturityModels](https://msetool.openmse.com/reference/Maturity-Models.md),
[`FecundityModels()`](https://msetool.openmse.com/reference/Fecundity-Models.md),
[`SelectivityModels()`](https://msetool.openmse.com/reference/Selectivity-Models.md),
[`RetentionModels()`](https://msetool.openmse.com/reference/Retention-Models.md)

## Examples

``` r

# List `Maturity` Models
MaturityModels()
#> Model: `?MSEtool::MaturityAtAge()`
#> Pars: `A50` and `A50_95`
#> Other argument(s): `Ages`
#> Class: `Maturity-at-Age-Model`
#> 
#> Model: `?MSEtool::MaturityAtLength()`
#> Pars: `L50` and `L50_95`
#> Other argument(s): `Length`
#> Class: `Maturity-at-Length-Model`
#> 
#> Model: `?MSEtool::MaturityAtWeight()`
#> Pars: `W50` and `W50_95`
#> Other argument(s): `Weight`
#> Class: `Maturity-at-Weight-Model`
#> 


# Mean-at-Age
GenMeanAtAge(Model="MaturityAtAge", 
             Pars=list(A50=5, A50_95=1),
             Ages=1:10)
#> , , Year = 1950
#> 
#>    Age
#> Sim            1            2           3    4   5    6         7         8
#>   1 7.673302e-06 0.0001457726 0.002762431 0.05 0.5 0.95 0.9972376 0.9998542
#>    Age
#> Sim         9        10
#>   1 0.9999923 0.9999996
#> 

# Mean-at-Length
GenMeanAtLength(Model="MaturityAtLength", 
                Pars=list(L50=50, L50_95=10),
                Length=seq(10,100,10))
#> , , Year = 1950
#> 
#>    Class
#> Sim           10           20          30   40  50   60        70        80
#>   1 7.673302e-06 0.0001457726 0.002762431 0.05 0.5 0.95 0.9972376 0.9998542
#>    Class
#> Sim        90       100
#>   1 0.9999923 0.9999996
#> 

# Mean-at-Weight
GenMeanAtWeight(Model="MaturityAtWeight",
                Pars=list(W50=3, W50_95=1),
                Weight=1:10)
#> , , Year = 1950
#> 
#>    Class
#> Sim           1    2   3    4         5         6         7         8 9 10
#>   1 0.002762431 0.05 0.5 0.95 0.9972376 0.9998542 0.9999923 0.9999996 1  1
#> 
```
