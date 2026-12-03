# Add an `ADD` instruction to a `dockerfile`

Adds an `ADD` instruction to copy files, directories, or remote files
from source to the container's filesystem at destination.

## Usage

``` r
dfi_add(dockerfile, src, dest)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- src:

  Source path (can be a URL or tar archive)

- dest:

  Destination path in the container

## Value

An updated `dockerfile` object with the `ADD` instruction added

## Details

`ADD` is similar to `COPY`, but with additional features:

- If `src` is a URL, the file is downloaded from the URL

- If `src` is a local tar archive, it will be automatically unpacked

Note that `COPY` is generally preferred for simple file copying because
it's more explicit and has fewer side effects than `ADD`.

## See also

[`dfi_copy()`](dfi_copy.md) for simpler file copying (generally
preferred) & [Official Docker `ADD`
documentation](https://docs.docker.com/engine/reference/builder/#add)

Other dockerfile instruction functions: [`dfi_arg()`](dfi_arg.md),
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
# Add a local file
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_add("local.txt", "/app/local.txt")
  
# Add a file from a URL
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_add("https://example.com/file.txt", "/app/file.txt")
```
