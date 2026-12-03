# Add an `EXPOSE` instruction to a `dockerfile`

Adds an `EXPOSE` instruction to inform Docker that the container will
listen on the specified network ports at runtime.

## Usage

``` r
dfi_expose(dockerfile, ports)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- ports:

  Ports to expose (numeric or character vector)

## Value

An updated `dockerfile` object with the `EXPOSE` instruction added

## Details

The `EXPOSE` instruction does not actually publish the port. It
functions as documentation between the person who builds the image and
the person who runs the container, about which ports are intended to be
published.

To actually publish the port when running the container, use the `-p`
flag in the `docker run` command.

## See also

[`dk_template_shiny()`](dk_template_shiny.md) for a template that
exposes Shiny ports, [`dk_template_plumber()`](dk_template_plumber.md)
for a template that exposes Plumber API ports, & [Official Docker
`EXPOSE`
documentation](https://docs.docker.com/engine/reference/builder/#expose)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_from()`](dfi_from.md),
[`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Expose a single port
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_expose(8080)
  
# Expose multiple ports
df <- dockerfile() |>
  dfi_from("rocker/shiny:4.4.0") |>
  dfi_expose(c(3838, 8080))
```
