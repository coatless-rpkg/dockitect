# Add patterns to a dockerignore object

Adds one or more patterns to a `dockerignore` object, avoiding
duplicates.

## Usage

``` r
di_add(dockerignore, pattern)
```

## Arguments

- dockerignore:

  A `dockerignore` object

- pattern:

  Character vector of patterns to add

## Value

An updated `dockerignore` object with the new patterns added

## Details

Patterns follow the same syntax as `.gitignore` files:

- Lines starting with `#` are comments

- Blank lines are ignored

- Trailing slashes `/` specify directories

- Patterns with special characters like `*`, `?`, and `[]` use glob
  syntax

- Lines starting with `!` negate a pattern (include a file that would
  otherwise be ignored)

## See also

[`di_remove()`](di_remove.md) for removing patterns &
[`di_replace()`](di_replace.md) for replacing patterns

Other dockerignore instruction functions: [`di_remove()`](di_remove.md),
[`di_replace()`](di_replace.md)

## Examples

``` r
di <- dockerignore()

# Add a single pattern
di <- di_add(di, ".git/")

# Add multiple patterns
di <- di_add(di, c("*.log", "node_modules/", "*.tmp"))
```
