# Add a `RUN` instruction to a `dockerfile`

Adds a `RUN` instruction to execute commands in a new layer on top of
the current image and commit the results.

## Usage

``` r
dfi_run(dockerfile, commands)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- commands:

  Commands to run (character vector for multiple commands)

## Value

An updated `dockerfile` object with the `RUN` instruction added

## Details

When providing multiple commands as a character vector, they will be
properly formatted with line continuations in the **Dockerfile**. This
is the recommended approach for package installations to reduce the
number of layers in the final image.

## See also

[`dfi_from()`](dfi_from.md) for setting the base image,
[`dfi_cmd()`](dfi_cmd.md) for specifying the default command to run, &
[Official Docker `RUN`
documentation](https://docs.docker.com/engine/reference/builder/#run)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_shell()`](dfi_shell.md),
[`dfi_stopsignal()`](dfi_stopsignal.md), [`dfi_user()`](dfi_user.md),
[`dfi_volume()`](dfi_volume.md), [`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Single command
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_run("apt update")
df
#> FROM rocker/r-ver:4.4.0
#> RUN apt update 

# Multiple commands in a single RUN (better practice)
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_run(c(
    "apt update",
    "apt install -y --no-install-recommends libcurl4-openssl-dev",
    "apt clean",
    "rm -rf /var/lib/apt/lists/*"
  ))
```
