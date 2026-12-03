# Add a `MAINTAINER` instruction to a `dockerfile` (deprecated)

Adds a `MAINTAINER` instruction to specify the author of the image. This
instruction is deprecated in favor of using `LABEL maintainer=...`.

## Usage

``` r
dfi_maintainer(dockerfile, maintainer)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- maintainer:

  Maintainer info (e.g., "Name <email@example.com>")

## Value

An updated `dockerfile` object with the `MAINTAINER` instruction added

## Details

The `MAINTAINER` instruction has been deprecated since Docker 1.13.0
(2017) in favor of using `LABEL maintainer=...`. This function is
provided for compatibility with older Dockerfiles, but new
**Dockerfile**s should use `dfi_label(maintainer = ...)` instead.

## See also

[`dfi_label()`](dfi_label.md) for the recommended way to specify the
maintainer & [Official Docker deprecated `MAINTAINER`
documentation](https://docs.docker.com/engine/reference/builder/#maintainer-deprecated)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_onbuild()`](dfi_onbuild.md),
[`dfi_run()`](dfi_run.md), [`dfi_shell()`](dfi_shell.md),
[`dfi_stopsignal()`](dfi_stopsignal.md), [`dfi_user()`](dfi_user.md),
[`dfi_volume()`](dfi_volume.md), [`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Using the deprecated MAINTAINER instruction
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_maintainer("John Doe <john@example.com>")
#> Warning: MAINTAINER is deprecated. Use `dfi_label(maintainer = ...)` instead.
df
#> FROM rocker/r-ver:4.4.0
#> MAINTAINER John Doe <john@example.com> 
   
# Better approach using LABEL
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_label(maintainer = "John Doe <john@example.com>")
df
#> FROM rocker/r-ver:4.4.0
#> LABEL maintainer="John Doe <john@example.com>" 
```
