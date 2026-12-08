# Unit Conversion Functions

A family of simple unit conversion functions for weight and length
measurements commonly used in fisheries stock assessments.

## Usage

``` r
lb2kg(x)

lb2mt(x)

kg2lb(x)

kg2mt(x)

kg2_1000lb(x)

inch2mm(x)

mm2inch(x)
```

## Arguments

- x:

  Numeric vector of values to convert.

## Value

Numeric vector of the same length as `x` in the target units.

## Details

**Weight:**

- `lb2kg(x)`: pounds → kilograms

- `lb2mt(x)`: pounds → metric tonnes

- `kg2lb(x)`: kilograms → pounds

- `kg2mt(x)`: kilograms → metric tonnes

- `kg2_1000lb(x)`: kilograms → thousands of pounds

**Length:**

- `inch2mm(x)`: inches → millimetres

- `mm2inch(x)`: millimetres → inches
