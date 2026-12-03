# Create a `dockerignore` template for raw data directories

Creates a `dockerignore` template with patterns to ignore common raw
data directories.

## Usage

``` r
dk_template_ignore_raw_data(.dockerignore = NULL)
```

## Arguments

- .dockerignore:

  Optional existing dockerignore object to add patterns to

## Value

A `dockerignore` object with raw data directory patterns

## Details

This template adds patterns to ignore common raw data directories
following the
[`usethis`](https://usethis.r-lib.org/reference/use_data.html) and
[Cookiecutter Data
Science](https://cookiecutter-data-science.drivendata.org/#directory-structure)
conventions:

- `data-raw/`

- `data/raw/`: Raw, immutable data

- `data/interim/`: Intermediate data that has been transformed

- `data/processed/`: The final, canonical data sets for modeling

- `data/external/`: Data from third party sources

Raw data is often large and not needed in the Docker image. Instead,
it's usually better to mount the data as a volume at runtime.

## See also

[`dk_template_ignore_data()`](dk_template_ignore_data.md) for ignoring
data file formats,
[`dk_template_ignore_common()`](dk_template_ignore_common.md) for a more
comprehensive template, [Cookiecutter Data Science Directory Structure
Overview](https://cookiecutter-data-science.drivendata.org/#directory-structure),
&
[`usethis::use_raw_data()`](https://usethis.r-lib.org/reference/use_data.html)

Other dockerignore template functions:
[`dk_template_ignore_common()`](dk_template_ignore_common.md),
[`dk_template_ignore_data()`](dk_template_ignore_data.md),
[`dk_template_ignore_editor()`](dk_template_ignore_editor.md),
[`dk_template_ignore_git()`](dk_template_ignore_git.md),
[`dk_template_ignore_node()`](dk_template_ignore_node.md),
[`dk_template_ignore_os()`](dk_template_ignore_os.md),
[`dk_template_ignore_packrat()`](dk_template_ignore_packrat.md),
[`dk_template_ignore_python()`](dk_template_ignore_python.md),
[`dk_template_ignore_r()`](dk_template_ignore_r.md),
[`dk_template_ignore_renv()`](dk_template_ignore_renv.md)

## Examples

``` r
# Create a new dockerignore with raw data patterns
di <- dk_template_ignore_raw_data()

# Add raw data patterns to an existing dockerignore
di <- dockerignore() |>
  di_add("*.log") |>
  dk_template_ignore_raw_data()
```
