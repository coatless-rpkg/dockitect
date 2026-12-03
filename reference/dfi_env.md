# Add an `ENV` instruction to a dockerfile

Adds one or more `ENV` instructions to set environment variables in the
container.

## Usage

``` r
dfi_env(dockerfile, ...)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- ...:

  Named environment variables

## Value

An updated `dockerfile` object with ENV instructions added

## Details

Environment variables set with `ENV` persist throughout the container's
runtime. Each variable is added as a separate `ENV` instruction in the
**Dockerfile**, making it easier to track changes in the Docker build
history.

## See also

[`dfi_arg()`](dfi_arg.md) for build-time variables & [Official Docker
`ENV`
documentation](https://docs.docker.com/engine/reference/builder/#env)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_expose()`](dfi_expose.md), [`dfi_from()`](dfi_from.md),
[`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Add a single environment variable
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_env(PATH = "/usr/local/bin:$PATH")
df
#> FROM rocker/r-ver:4.4.0
#> ENV PATH /usr/local/bin:$PATH 
 
# Add multiple environment variables
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_env(
    DEBIAN_FRONTEND = "noninteractive",
    TZ = "America/Chicago",
    LANG = "en_US.UTF-8"
  )
df
#> FROM rocker/r-ver:4.4.0
#> ENV DEBIAN_FRONTEND noninteractive
#> ENV TZ America/Chicago
#> ENV LANG en_US.UTF-8 
```
