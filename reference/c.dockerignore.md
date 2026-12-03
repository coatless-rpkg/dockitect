# Combine multiple `dockerignore` objects

Merges patterns from multiple `dockerignore` objects into a single one.
This is useful for combining different template patterns.

## Usage

``` r
# S3 method for class 'dockerignore'
c(...)
```

## Arguments

- ...:

  `dockerignore` objects to combine

## Value

A new `dockerignore` object with combined patterns from all inputs

## See also

[`dockerignore()`](dockerignore.md) for creating a new `dockerignore`
object & [`dk_template_ignore_common()`](dk_template_ignore_common.md)
for adding common patterns

Other dockerignore core functions:
[`check_dockerignore()`](check_dockerignore.md),
[`dockerignore()`](dockerignore.md),
[`is_dockerignore()`](is_dockerignore.md),
[`print.dockerignore()`](print.dockerignore.md)

## Examples

``` r
# Create dockerignore objects with different patterns
di_git <- dk_template_ignore_git()
di_r <- dk_template_ignore_r()

# Combine them
di_combined <- c(di_git, di_r)
```
