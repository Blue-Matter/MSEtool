# Import SS3 Report directories with optional parallel processing

Import SS3 Report directories with optional parallel processing

## Usage

``` r
ImportSSReport(
  SSDir,
  parallel = FALSE,
  silent = FALSE,
  r4ssMessages = FALSE,
  ...
)
```

## Arguments

- SSDir:

  Character vector of SS3 report directories, or a pre-parsed
  [`r4ss::SS_output`](https://r4ss.github.io/r4ss/reference/SS_output.html)
  list or `RepList` object

- parallel:

  Logical; whether to use parallel processing (default FALSE)

- silent:

  Logical; suppress progress messages (default FALSE)

- r4ssMessages:

  Logical; show messages issued by
  [`r4ss::SS_output`](https://r4ss.github.io/r4ss/reference/SS_output.html)
  while reading the output (default FALSE)

- ...:

  Additional arguments passed to
  [`r4ss::SS_output`](https://r4ss.github.io/r4ss/reference/SS_output.html)

## Value

A named `RepList` object: a list of parsed
[`r4ss::SS_output`](https://r4ss.github.io/r4ss/reference/SS_output.html)
lists, one per SS3 directory, with integer-character names (`"1"`,
`"2"`, ...)

## See also

[`ImportSS()`](https://msetool.openmse.com/reference/ImportSS.md),
[`SetupParallel()`](https://msetool.openmse.com/reference/SetupParallel.md),
[`DisableParallel()`](https://msetool.openmse.com/reference/SetupParallel.md)

openMSE Technical Manual: [Importing Stock
Synthesis](https://docs.openmse.com/om-import.html#sec-om-import-ss3)
