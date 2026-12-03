# Add an `ENTRYPOINT` instruction to a `dockerfile`

Adds an `ENTRYPOINT` instruction to configure a container that will run
as an executable.

## Usage

``` r
dfi_entrypoint(dockerfile, entrypoint)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- entrypoint:

  Entrypoint command (character vector or string)

## Value

An updated `dockerfile` object with the `ENTRYPOINT` instruction added

## Details

The `ENTRYPOINT` instruction defines the executable that will be run
when the container starts. Any command line arguments passed to
`docker run` will be appended to the entrypoint command.

When used together with `CMD`, the `CMD` instruction provides default
arguments to the `ENTRYPOINT` command that can be overridden at runtime.

The function automatically converts the command to JSON array format if
a vector is provided, which is the recommended approach for proper
signal handling.

## See also

[`dfi_cmd()`](dfi_cmd.md) for providing default arguments to the
entrypoint & [Official Docker `ENTRYPOINT`
documentation](https://docs.docker.com/engine/reference/builder/#entrypoint)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_env()`](dfi_env.md),
[`dfi_expose()`](dfi_expose.md), [`dfi_from()`](dfi_from.md),
[`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Simple entrypoint
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_entrypoint("R")
df
#> FROM rocker/r-ver:4.4.0
#> ENTRYPOINT R 
   
# Array format (recommended)
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_entrypoint(c("R", "--no-save"))
df
#> FROM rocker/r-ver:4.4.0
#> ENTRYPOINT ["R","--no-save"] 
```
