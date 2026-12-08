# Check and log errors from a Management Procedure

Internal helper function to standardize error handling for Management
Procedures (MPs). If the MP returns a valid `Advice` object, it is
returned unchanged. If the MP returns a different type or a `try-error`,
a short error message is returned for the log. Validation failures from
`.CheckAdvice()` report the validation message and the stock/complex
name.

## Usage

``` r
.LogMPError(Advice, MPName, Data, Sim, Year)
```

## Arguments

- Advice:

  The result returned by the MP. Should be of class `advice`.

- MPName:

  Character. Name of the Management Procedure.

- Data:

  An object containing the simulation data (typically an OM or Data
  object).

- Sim:

  Integer. Simulation number.

- Year:

  Integer. Current simulation year.

## Value

`Advice` if it is a valid advice object; otherwise a character error
message.
