# Add an `ARG` instruction to a `dockerfile`

Adds an `ARG` instruction to define a variable that users can pass at
build-time to the builder using the `--build-arg` flag.

## Usage

``` r
dfi_arg(dockerfile, name, default = NULL)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- name:

  Argument name

- default:

  Default value (optional)

## Value

An updated `dockerfile` object with the `ARG` instruction added

## Details

Build arguments are only available during the build of a Docker image
and not when a container is running. They can be used to parameterize
the build process, allowing users to specify values like versions or
configuration options at build time.

When building the image, use:

    docker build --build-arg R_VERSION=4.4.0 -t my-image .

## See also

[`dfi_env()`](dfi_env.md) for runtime environment variables & [Official
Docker `ARG`
documentation](https://docs.docker.com/engine/reference/builder/#arg)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_cmd()`](dfi_cmd.md), [`dfi_copy()`](dfi_copy.md),
[`dfi_entrypoint()`](dfi_entrypoint.md), [`dfi_env()`](dfi_env.md),
[`dfi_expose()`](dfi_expose.md), [`dfi_from()`](dfi_from.md),
[`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Define an argument with no default
df <- dockerfile() |>
  dfi_arg("R_VERSION") |>
  dfi_from(paste0("rocker/r-ver:", "$R_VERSION"))
df
#> ARG R_VERSION
#> FROM rocker/r-ver:$R_VERSION 
   
# Define an argument with a default value
df <- dockerfile() |>
  dfi_arg("R_VERSION", "4.4.0") |>
  dfi_from(paste0("rocker/r-ver:", "$R_VERSION"))
df
#> ARG R_VERSION=4.4.0
#> FROM rocker/r-ver:$R_VERSION 
```
