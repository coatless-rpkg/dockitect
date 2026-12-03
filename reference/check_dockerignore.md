# Ensure an object is a `dockerignore`

Verifies that the provided object is a valid `dockerignore` class
object, throwing an error if not. Useful for validation inside functions
that expect `dockerignore` objects.

## Usage

``` r
check_dockerignore(dockerignore)
```

## Arguments

- dockerignore:

  Object to check

## Value

Invisibly returns `TRUE` if valid, otherwise throws an error

## See also

[`is_dockerignore()`](is_dockerignore.md) for checking if an object is a
dockerignore & [`dockerignore()`](dockerignore.md) for creating a
dockerignore object

Other dockerignore core functions:
[`c.dockerignore()`](c.dockerignore.md),
[`dockerignore()`](dockerignore.md),
[`is_dockerignore()`](is_dockerignore.md),
[`print.dockerignore()`](print.dockerignore.md)

## Examples

``` r
di <- dockerignore()
check_dockerignore(di)  # Valid, returns TRUE invisibly

if (FALSE) { # \dontrun{
# This would throw an error
check_dockerignore(list())
} # }
```
