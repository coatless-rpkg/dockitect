# Print method for dockerignore objects

Displays the contents of a dockerignore object in a readable format,
showing each pattern on a new line as it would appear in an actual
.dockerignore file.

## Usage

``` r
# S3 method for class 'dockerignore'
print(x, ...)
```

## Arguments

- x:

  A `dockerignore` object

- ...:

  Additional arguments (not used)

## Value

Invisibly returns the dockerignore object

## See also

[`dockerignore()`](dockerignore.md) for creating a dockerignore object &
[`write_dockerignore()`](write_dockerignore.md) for writing to a
.dockerignore file

Other dockerignore core functions:
[`c.dockerignore()`](c.dockerignore.md),
[`check_dockerignore()`](check_dockerignore.md),
[`dockerignore()`](dockerignore.md),
[`is_dockerignore()`](is_dockerignore.md)

## Examples

``` r
di <- dockerignore() |>
  di_add(c(".git/", "*.log", "node_modules/"))
print(di)
#> .git/
#> *.log
#> node_modules/ 
```
