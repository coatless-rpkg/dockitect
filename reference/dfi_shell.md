# Add a `SHELL` instruction to a `dockerfile`

Adds a `SHELL` instruction to override the default shell used for
commands.

## Usage

``` r
dfi_shell(dockerfile, shell)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- shell:

  Shell command and parameters (character vector or string)

## Value

An updated `dockerfile` object with the `SHELL` instruction added

## Details

The `SHELL` instruction allows overriding the default shell used for the
shell form of commands. The default shell on Linux is
`["/bin/sh", "-c"]`, and on Windows is `["cmd", "/S", "/C"]`.

This instruction is particularly useful for:

- Using bash-specific features

- Enabling better error handling with options like `-e` (exit on error)

- Setting up pipefail to catch errors in pipelines

The function automatically converts the shell command to JSON array
format if provided as a vector.

## See also

[`dfi_run()`](dfi_run.md) for executing commands with the shell &
[Official Docker `SHELL`
documentation](https://docs.docker.com/engine/reference/builder/#shell)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_stopsignal()`](dfi_stopsignal.md), [`dfi_user()`](dfi_user.md),
[`dfi_volume()`](dfi_volume.md), [`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Set shell to bash with expanded error messaging
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_shell(c("/bin/bash", "-e", "-o", "pipefail", "-c"))
df
#> FROM rocker/r-ver:4.4.0
#> SHELL ["/bin/bash","-e","-o","pipefail","-c"] 
```
