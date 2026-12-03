# Test if an object is a dockerignore

Checks whether the provided object is a valid `dockerignore` class
object.

## Usage

``` r
is_dockerignore(x)
```

## Arguments

- x:

  Object to test

## Value

`TRUE` if `x` is a dockerignore object, `FALSE` otherwise

## See also

[`dockerignore()`](dockerignore.md) for creating a dockerignore object &
[`check_dockerignore()`](check_dockerignore.md) for ensuring an object
is a dockerignore (with error)

Other dockerignore core functions:
[`c.dockerignore()`](c.dockerignore.md),
[`check_dockerignore()`](check_dockerignore.md),
[`dockerignore()`](dockerignore.md),
[`print.dockerignore()`](print.dockerignore.md)

## Examples

``` r
di <- dockerignore()
is_dockerignore(di)  # TRUE
#> [1] TRUE
is_dockerignore(list())  # FALSE
#> [1] FALSE
```
