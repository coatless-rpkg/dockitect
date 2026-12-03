# Remove patterns from a `dockerignore` object

Removes one or more patterns from a `dockerignore` object.

## Usage

``` r
di_remove(dockerignore, pattern)
```

## Arguments

- dockerignore:

  A `dockerignore` object

- pattern:

  Character vector of patterns to remove

## Value

An updated `dockerignore` object with the specified patterns removed

## See also

[`di_add()`](di_add.md) for adding patterns &
[`di_replace()`](di_replace.md) for replacing patterns

Other dockerignore instruction functions: [`di_add()`](di_add.md),
[`di_replace()`](di_replace.md)

## Examples

``` r
# Create a dockerignore object and add some patterns
di <- dockerignore() |>
  di_add(c(".git/", "*.log", "node_modules/"))

# Remove a pattern
di <- di_remove(di, "*.log")
```
