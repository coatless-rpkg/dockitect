# Add a `LABEL` instruction to a `dockerfile`

Adds a `LABEL` instruction to include metadata in the Docker image.

## Usage

``` r
dfi_label(dockerfile, ...)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- ...:

  Named labels as key-value pairs

## Value

An updated `dockerfile` object with the `LABEL` instruction added

## Details

Labels are key-value pairs that add metadata to your image. They can be
used to organize images, record licensing information, annotate build
information, or help with image automation.

[Common label
conventions](https://github.com/opencontainers/image-spec/blob/main/annotations.md)
include:

- `maintainer`: The person responsible for the image

- `org.opencontainers.image.authors`: Image authors

- `org.opencontainers.image.version`: Version of the packaged software

- `org.opencontainers.image.source`: URL to the source code

## See also

[`dfi_maintainer()`](dfi_maintainer.md) for the deprecated maintainer
instruction & [Official Docker `LABEL`
documentation](https://docs.docker.com/engine/reference/builder/#label)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Add a single label
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_label(maintainer = "user@example.com")
df
#> FROM rocker/r-ver:4.4.0
#> LABEL maintainer="user@example.com" 

# Add multiple labels
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_label(
    maintainer = "user@example.com",
    version = "1.0.0",
    description = "Example R application",
    org.opencontainers.image.source = "https://github.com/user/repo"
  )
df
#> FROM rocker/r-ver:4.4.0
#> LABEL maintainer="user@example.com" version="1.0.0" description="Example R application" org.opencontainers.image.source="https://github.com/user/repo" 
```
