# Is a snowfall (legacy engine) cluster running?

Safe wrapper around
[`snowfall::sfIsRunning()`](https://rdrr.io/pkg/snowfall/man/snowfall-b-init.html)
for use in the legacy engine, now that `snowfall` is an optional
(`Suggests`) dependency: returns `FALSE` if `snowfall` isn't installed
rather than erroring, so sequential legacy runs work without it.

## Usage

``` r
.sfIsRunning()
```
