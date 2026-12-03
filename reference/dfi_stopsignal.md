# Add a `STOPSIGNAL` instruction to a `dockerfile`

Adds a `STOPSIGNAL` instruction to set the system call signal that will
be sent to the container to exit.

## Usage

``` r
dfi_stopsignal(dockerfile, signal)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- signal:

  Signal for stopping container (e.g., "SIGTERM", "9")

## Value

An updated `dockerfile` object with the `STOPSIGNAL` instruction added

## Details

The `STOPSIGNAL` instruction sets the system call signal that will be
sent to the container to request it to exit. The signal can be specified
as a signal name in the format `SIGNAME` (e.g., `SIGTERM`), or as an
unsigned number (e.g., `15`).

By default, Docker sends `SIGTERM` to containers when they need to be
stopped. If the container doesn't exit within the timeout period
(default 10 seconds), Docker sends `SIGKILL` to forcibly terminate it.

## See also

[`dfi_healthcheck()`](dfi_healthcheck.md) for configuring container
health checks & [Official Docker `STOPSIGNAL`
documentation](https://docs.docker.com/engine/reference/builder/#stopsignal)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_user()`](dfi_user.md),
[`dfi_volume()`](dfi_volume.md), [`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Set SIGTERM as the stop signal
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_stopsignal("SIGTERM")
df
#> FROM rocker/r-ver:4.4.0
#> STOPSIGNAL SIGTERM 
   
# Set using signal number
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_stopsignal("15")
df
#> FROM rocker/r-ver:4.4.0
#> STOPSIGNAL 15 
```
