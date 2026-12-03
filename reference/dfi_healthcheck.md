# Add a `HEALTHCHECK` instruction to a `dockerfile`

Adds a `HEALTHCHECK` instruction to tell Docker how to test if a
container is still working properly.

## Usage

``` r
dfi_healthcheck(
  dockerfile,
  command,
  interval = NULL,
  timeout = NULL,
  start_period = NULL,
  retries = NULL
)
```

## Arguments

- dockerfile:

  A `dockerfile` object

- command:

  Health check command

- interval:

  Interval between checks (e.g., "30s")

- timeout:

  Timeout for checks (e.g., "5s")

- start_period:

  Initial grace period (e.g., "5s")

- retries:

  Number of retries

## Value

An updated `dockerfile` object with the `HEALTHCHECK` instruction added

## Details

The `HEALTHCHECK` instruction tells Docker how to determine if a
container is healthy. The command should exit with 0 if the container is
healthy, or with 1 if it's unhealthy. This is particularly useful for
web applications or services where you want to ensure they're running
correctly.

Parameter meanings:

- `interval`: How often to run the check (default: 30s)

- `timeout`: Maximum time the check can take (default: 30s)

- `start-period`: Grace period before counting retries (default: 0s)

- `retries`: Number of consecutive failures needed to mark unhealthy
  (default: 3)

## See also

[`dk_template_shiny()`](dk_template_shiny.md) for a template for Shiny
apps, [`dk_template_plumber()`](dk_template_plumber.md) for a template
for Plumber APIs, & [Official Docker `HEALTHCHECK`
documentation](https://docs.docker.com/engine/reference/builder/#healthcheck)

Other dockerfile instruction functions: [`dfi_add()`](dfi_add.md),
[`dfi_arg()`](dfi_arg.md), [`dfi_cmd()`](dfi_cmd.md),
[`dfi_copy()`](dfi_copy.md), [`dfi_entrypoint()`](dfi_entrypoint.md),
[`dfi_env()`](dfi_env.md), [`dfi_expose()`](dfi_expose.md),
[`dfi_from()`](dfi_from.md), [`dfi_label()`](dfi_label.md),
[`dfi_maintainer()`](dfi_maintainer.md),
[`dfi_onbuild()`](dfi_onbuild.md), [`dfi_run()`](dfi_run.md),
[`dfi_shell()`](dfi_shell.md), [`dfi_stopsignal()`](dfi_stopsignal.md),
[`dfi_user()`](dfi_user.md), [`dfi_volume()`](dfi_volume.md),
[`dfi_workdir()`](dfi_workdir.md)

## Examples

``` r
# Simple health check using curl
df <- dockerfile() |>
  dfi_from("rocker/shiny:4.4.0") |>
  dfi_healthcheck("curl -f http://localhost:3838/ || exit 1",
                   interval = "30s",
                   timeout = "10s",
                   retries = 3)
df
#> FROM rocker/shiny:4.4.0
#> HEALTHCHECK --interval=30s --timeout=10s --retries=3 CMD curl -f http://localhost:3838/ || exit 1 
```
