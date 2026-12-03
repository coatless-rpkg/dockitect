# Add a `WORKDIR` instruction to a `dockerfile`

Adds a `WORKDIR` instruction to set the working directory for any
subsequent `RUN`, `CMD`, `ENTRYPOINT`, `COPY`, and `ADD` instructions.

## Usage

``` r
dfi_workdir(dockerfile, path)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- path:

  Working directory path in the container

## Value

An updated `dockerfile` object with the `WORKDIR` instruction added

## Details

The `WORKDIR` instruction can be used multiple times in a
**Dockerfile**. If a relative path is provided, it will be relative to
the previous `WORKDIR` instruction. If the directory doesn't exist, it
will be created.

## See also

[`dfi_copy()`](dfi_copy.md) for copying files into the container,
[`dfi_run()`](dfi_run.md) for executing commands in the working
directory, & [Official Docker `WORKDIR`
documentation](https://docs.docker.com/engine/reference/builder/#workdir)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md)

## Examples

``` r
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_workdir("/app") |>
  dfi_copy(".", "/app/")
```
