# Test if an object is a `dockerfile`

Checks whether the provided object is a valid `dockerfile` class object.

## Usage

``` r
is_dockerfile(x)
```

## Arguments

- x:

  Object to test

## Value

`TRUE` if `x` is a `dockerfile` object, `FALSE` otherwise

## See also

[`dockerfile()`](dockerfile.md) for creating a `dockerfile` object &
[`check_dockerfile()`](check_dockerfile.md) for ensuring an object is a
`dockerfile` (with error)

Other dockerfile core functions:
[`add_dockerfile_line()`](add_dockerfile_line.md),
[`check_dockerfile()`](check_dockerfile.md),
[`dockerfile()`](dockerfile.md),
[`print.dockerfile()`](print.dockerfile.md)

## Examples

``` r
df <- dockerfile()
is_dockerfile(df)
#> [1] TRUE
is_dockerfile(list())
#> [1] FALSE
```
