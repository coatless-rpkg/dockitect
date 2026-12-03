# Add a line to a `dockerfile` and update metadata

Adds a line to a `dockerfile` and updates its metadata based on the
instruction. This is an internal function used by the more specific
`dfi_*` functions.

## Usage

``` r
add_dockerfile_line(dockerfile, instruction, args)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- instruction:

  Docker instruction (e.g., `"FROM"`, `"RUN"`)

- args:

  Arguments for the instruction

## Value

Updated `dockerfile` object with the new line and updated metadata

## Details

This internal function handles:

- Adding the instruction with proper formatting

- Handling multi-line arguments with appropriate indentation

- Updating metadata for special instructions like `FROM`

For `FROM` instructions, it extracts and stores:

- Base image name

- Package manager

- Operating system

- R version (for `rocker/r-ver:version` images)

## See also

[`dfi_from()`](dfi_from.md) for adding a FROM instruction &
[`dfi_run()`](dfi_run.md) for adding a RUN instruction

Other dockerfile core functions:
[`check_dockerfile()`](check_dockerfile.md),
[`dockerfile()`](dockerfile.md), [`is_dockerfile()`](is_dockerfile.md),
[`print.dockerfile()`](print.dockerfile.md)
