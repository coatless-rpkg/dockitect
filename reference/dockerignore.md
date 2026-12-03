# Create a new `dockerignore` object

Creates an empty \`dockerignore“ object that can be populated with
patterns to ignore during Docker builds.

## Usage

``` r
dockerignore()
```

## Value

A `dockerignore` object with a `patterns` character vector

## See also

[`di_add()`](di_add.md) for adding patterns,
[`write_dockerignore()`](write_dockerignore.md) for writing to a
.dockerignore file, &
[`dk_template_ignore_common()`](dk_template_ignore_common.md) for adding
common patterns

Other dockerignore core functions:
[`c.dockerignore()`](c.dockerignore.md),
[`check_dockerignore()`](check_dockerignore.md),
[`is_dockerignore()`](is_dockerignore.md),
[`print.dockerignore()`](print.dockerignore.md)

## Examples

``` r
# Create a new dockerignore object
di <- dockerignore()

# Add patterns
di <- di_add(di, c(".git/", "*.log"))
```
