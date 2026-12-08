# Validate the class of an object

Checks whether a given object inherits from one or more specified
classes. Throws an informative error if the object does not match any of
the allowed classes.

## Usage

``` r
.CheckClass(object, class = "om", name = "OM", type = "Argument")
```

## Arguments

- object:

  The object to check.

- class:

  Character vector of allowed class names. Default is `"om"`.

- name:

  Name of the object, used in error messages. Default is `"OM"`.

- type:

  Character string describing the type of check (e.g., `"Argument"`).
  Default is `"Argument"`.

  The function tests whether `object` inherits from any class listed in
  `class`.

## Value

Invisibly returns the input `object` if it passes the class check.
