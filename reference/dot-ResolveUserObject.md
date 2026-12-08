# Resolve a Free Name of an MP to a User Object

Looks up `name` along the enclosing environments of an MP or helper
function, starting at `env`. Returns the object when it is defined in
user code (a closure frame, the global environment, or an attached
package that is not attached by default) and `NULL` when it is provided
by MSEtool, its imports, base R, a default package, or is not found.

## Usage

``` r
.ResolveUserObject(name, env)
```

## Arguments

- name:

  Character. The free name.

- env:

  The environment the name is looked up from.

## Value

A list with element `value`, or `NULL`.
