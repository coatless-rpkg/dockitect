# Create a new `dockerfile` object

Creates an empty `dockerfile` object that can be populated with Docker
instructions.

## Usage

``` r
dockerfile()
```

## Value

A `dockerfile` object with the following structure:

- `lines`: Character vector containing Dockerfile instructions

- `metadata`: List containing metadata about the Dockerfile:

  - `base_image`: Base image name

  - `package_manager`: Package manager type (e.g., "apt", "yum")

  - `r_version`: R version (if using a rocker image)

  - `distribution`: Linux distribution flavor

## See also

[`is_dockerfile()`](is_dockerfile.md) for checking if an object is a
dockerfile, [`dfi_from()`](dfi_from.md) for adding a base image, &
[`write_dockerfile()`](write_dockerfile.md) for writing a dockerfile to
disk

Other dockerfile core functions:
[`add_dockerfile_line()`](add_dockerfile_line.md),
[`check_dockerfile()`](check_dockerfile.md),
[`is_dockerfile()`](is_dockerfile.md),
[`print.dockerfile()`](print.dockerfile.md)

## Examples

``` r
# Create a new dockerfile
df <- dockerfile()

# Add instruction for a base image
df <- dfi_from(df, "rocker/r-ver:4.4.0")
df
#> FROM rocker/r-ver:4.4.0 

# Add an instruction to run a command to update system packages
df <- dfi_run(df, "apt update")
df
#> FROM rocker/r-ver:4.4.0
#> RUN apt update 
```
