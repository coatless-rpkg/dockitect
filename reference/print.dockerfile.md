# Print method for `dockerfile` objects

Displays the contents of a `dockerfile` object in a readable format,
showing each instruction on a new line as it would appear in an actual
**Dockerfile**.

## Usage

``` r
# S3 method for class 'dockerfile'
print(x, ...)
```

## Arguments

- x:

  A `dockerfile` object

- ...:

  Additional arguments (not used)

## Value

Invisibly returns the `dockerfile` object

## See also

[`dockerfile()`](dockerfile.md) for creating a `dockerfile` object

Other dockerfile core functions:
[`add_dockerfile_line()`](add_dockerfile_line.md),
[`check_dockerfile()`](check_dockerfile.md),
[`dockerfile()`](dockerfile.md), [`is_dockerfile()`](is_dockerfile.md)

## Examples

``` r
# Create a new dockerfile and add a couple of instructions
df <- dockerfile() |>
  dfi_from("rocker/r-ver:latest") |>
  dfi_run("apt-get update")

# Print the dockerfile
print(df)
#> FROM rocker/r-ver:latest
#> RUN apt-get update 
```
