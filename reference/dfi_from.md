# Add a `FROM` instruction to a `dockerfile`

Adds a `FROM` instruction to specify the base image for the Docker
build. This is typically the first instruction in a **Dockerfile**.

## Usage

``` r
dfi_from(dockerfile, image, as = NULL)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- image:

  Base image name (e.g., "rocker/r-ver:4.4.0")

- as:

  Name for this build stage (optional, for multi-stage builds)

## Value

An updated `dockerfile` object with the `FROM` instruction added

## Details

The `FROM` instruction initializes a new build stage and sets the base
image. The metadata for the `dockerfile` object (package manager, OS,
and R version) is automatically updated based on the base image.

## See also

[`dockerfile()`](dockerfile.md) for creating a dockerfile object,
[`dfi_run()`](dfi_run.md) for adding commands to run in the container, &
[Official Docker `FROM`
documentation](https://docs.docker.com/engine/reference/builder/#from)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Use a specific R version
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0")
df
#> FROM rocker/r-ver:4.4.0 

# Use a multi-stage build
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0", as = "build")
df
#> FROM rocker/r-ver:4.4.0 AS build 
```
