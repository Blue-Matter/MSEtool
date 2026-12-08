# Length-at-Age Growth Models

Length-at-age (LAA) growth models

## Usage

``` r
vonBert(Ages, Linf, K, t0 = 0)

Brody(Ages, L0, Linf, K)

Gompertz(Ages, Linf, g, a)

Richards(Ages, Linf, K, t0 = 0, d = 1)

LengthModels(full = TRUE, print = TRUE)
```

## Arguments

- Ages:

  Numeric vector of ages (always in years).

- Linf:

  asymptotic length (used by von Bertalanffy, Gompertz, Brody)

- K:

  growth coefficient (used by von Bertalanffy, Brody)

- t0:

  theoretical age at zero length (von Bertalanffy)

- L0:

  length at age 0 (Brody)

- g:

  growth rate parameter (Gompertz)

- a:

  age at inflection (Gompertz)

- d:

  Richards shape parameter. `d = 1` recovers von Bertalanffy; `d < 1`
  gives faster early growth; `d > 1` gives slower early growth.

- full:

  Logical. Provide a complete table (TRUE) or just the model names
  (FALSE)?

- print:

  Logical. Print out the results (TRUE) or just return the data.frame
  (FALSE)?

## Value

- `LengthModels()` invisibly returns a data frame containing the models

- Growth models: Numeric vector of expected lengths at age.

## Details

`LengthModels()` prints the list of models and parameters to the console

- **von Bertalanffy**: \$\$L(a) = L\_\infty (1 - e^{-K (a - t_0)})\$\$

- **Brody**: \$\$L(a) = L\_\infty - (L\_\infty - L_0) e^{-K a}\$\$

- **Gompertz**: \$\$L(a) = L\_\infty \exp(-\exp(-g (a - a)))\$\$

- **Richards**: \$\$L(a) = L\_\infty \left(1 - e^{-K(a -
  t_0)}\right)^{1/d}\$\$

## See also

[`Ages()`](https://msetool.openmse.com/reference/Ages.md),
[`Length()`](https://msetool.openmse.com/reference/Length.md),
[`Stock()`](https://msetool.openmse.com/reference/Stock.md)

openMSE Technical Manual:
[Length-at-Age](https://docs.openmse.com/tech-life-history.html#sec-tech-laa)

## Examples

``` r

Ages <- 0:15

L_vb <- vonBert(Ages, Linf = 100, K = 0.25, t0 = -0.5)
L_brody <- Brody(Ages, L0 = 10, Linf = 100, K = 0.3)
L_gompertz <- Gompertz(Ages, Linf = 100, g = 0.35, a = 3)
L_richards <- Richards(Ages, Linf = 100, K = 0.3, t0 = -0.5, d = 0.8)

df <- data.frame(
  Age = Ages,
  vonBert = L_vb,
  Brody = L_brody,
  Gompertz = L_gompertz,
  Richards = L_richards
)

matplot(df$Age, df[,-1], type = "l", lty = 1, lwd = 2,
        col = c("blue", "red", "green", "purple"),
        xlab = "Age (years)", ylab = "Length",
        main = "Length-at-Age Models")
legend("bottomright", legend = colnames(df)[-1],
       col = c("blue", "red", "green", "purple"), lty = 1, lwd = 2)

```
