# Ensure an object is a `dockerfile`

Verifies that the provided object is a valid `dockerfile` class object,
throwing an error if not. Useful for validation inside functions that
expect `dockerfile` objects.

## Usage

``` r
check_dockerfile(dockerfile)
```

## Arguments

- dockerfile:

  Object to check

## Value

Invisibly returns `TRUE` if valid, otherwise throws an error

## See also

[`is_dockerfile()`](is_dockerfile.md) for checking if an object is a
dockerfile & [`dockerfile()`](dockerfile.md) for creating a dockerfile
object

Other dockerfile core functions:
[`add_dockerfile_line()`](add_dockerfile_line.md),
[`dockerfile()`](dockerfile.md), [`is_dockerfile()`](is_dockerfile.md),
[`print.dockerfile()`](print.dockerfile.md)

## Examples

``` r
df <- dockerfile()
check_dockerfile(df)
if (FALSE) { # \dontrun{
# This would throw an error
check_dockerfile(list())
} # }
```
