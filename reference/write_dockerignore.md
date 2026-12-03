# Write a `dockerignore` object to a file

Writes a `dockerignore` object to disk as a formatted **.dockerignore**
file.

## Usage

``` r
write_dockerignore(dockerignore, file = ".dockerignore")
```

## Arguments

- dockerignore:

  A `dockerignore` object

- file:

  Output file path (default: `".dockerignore"`)

## Value

Invisibly returns the `dockerignore` object

## See also

[`read_dockerignore()`](read_dockerignore.md) for reading a
.dockerignore file from disk & [`dockerignore()`](dockerignore.md) for
creating a new dockerignore object

Other dockerignore I/O functions:
[`read_dockerignore()`](read_dockerignore.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Create and write a .dockerignore file
dockerignore() |>
  di_add(c(".git/", "*.log")) |>
  write_dockerignore()
} # }
```
