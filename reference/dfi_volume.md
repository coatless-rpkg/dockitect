# Add a `VOLUME` instruction to a `dockerfile`

Adds a `VOLUME` instruction to create a mount point with the specified
name and mark it as holding externally mounted volumes.

## Usage

``` r
dfi_volume(dockerfile, paths)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- paths:

  Path(s) to create as volumes

## Value

An updated `dockerfile` object with the `VOLUME` instruction added

## Details

The `VOLUME` instruction creates a mount point and marks it as being
externally mounted. This is useful for:

- Persistent data that should survive container restarts

- Data you want to share between containers

- Data you want to access from the host

Note that the actual binding of host directories happens at runtime
using the `-v` flag with `docker run`, not during the image build.

## See also

[`dk_template_base()`](dk_template_base.md) for a template that sets up
common volume patterns & [Official Docker `VOLUME`
documentation](https://docs.docker.com/engine/reference/builder/#volume)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_healthcheck()`](dfi_healthcheck.md),
[`dfi_label()`](dfi_label.md), [`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Create a single volume
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_volume("/data")
df 
#> FROM rocker/r-ver:4.4.0
#> VOLUME /data 
   
# Create multiple volumes
df <- dockerfile() |>
  dfi_from("rocker/r-ver:4.4.0") |>
  dfi_volume(c("/data", "/output", "/config"))
df
#> FROM rocker/r-ver:4.4.0
#> VOLUME ["/data","/output","/config"] 
```
