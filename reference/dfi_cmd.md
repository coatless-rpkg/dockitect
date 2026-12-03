# Add a `CMD` instruction to a `dockerfile`

Adds a `CMD` instruction to provide defaults for an executing container.
These defaults can be executable programs or commands to be executed
when the container starts.

## Usage

``` r
dfi_cmd(dockerfile, command)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- command:

  Command to run (character vector or string)

## Value

An updated `dockerfile` object with the `CMD` instruction added

## Details

The function automatically converts the command to JSON array format,
which is the recommended approach for better signal handling. Only one
`CMD` instruction is effective in a **Dockerfile**; if multiple are
specified, only the last one will take effect.

## See also

[`dfi_entrypoint()`](dfi_entrypoint.md) for defining the main executable
of the container, [`dfi_run()`](dfi_run.md) for executing commands
during the build, & [Official Docker `CMD`
documentation](https://docs.docker.com/engine/reference/builder/#cmd)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_copy()`](dfi_copy.md),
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
# Simple command
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_copy("script.R", "/app/script.R") |>
  dfi_cmd("Rscript /app/script.R")

# Array format (recommended)
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_cmd(c("R", "--no-save"))
```
