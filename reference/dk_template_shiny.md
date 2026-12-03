# Create a Shiny app dockerfile template

Create a Shiny app dockerfile template

## Usage

``` r
dk_template_shiny(
  r_version = NULL,
  port = 3838,
  app_dir = ".",
  additional_pkgs = NULL
)
```

## Arguments

- r_version:

  R version to use (default: current version)

- port:

  Port to expose (default: 3838)

- app_dir:

  Local directory with Shiny app (default: ".")

- additional_pkgs:

  Additional R packages to install

## Value

A dockerfile object
