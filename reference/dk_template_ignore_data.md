# Create a `dockerignore` template for data-related files

Creates a \`dockerignore“ template with patterns to ignore common data
files and directories.

## Usage

``` r
dk_template_ignore_data(.dockerignore = NULL, raw = TRUE)
```

## Arguments

- .dockerignore:

  Optional existing dockerignore object to add patterns to

- raw:

  Include raw data directories (default: TRUE)

## Value

A `dockerignore` object with data-related ignore patterns

## Details

This template adds patterns to ignore common data files and directories
that are often large and can significantly slow down Docker builds. It
includes patterns for various data file formats:

- `data/`: Data directories

- `*.csv`, `*.tsv`: CSV and TSV files

- `*.xls*`: Excel files

- `*.db`, `*.sqlite*`: Database files

- `*.h5`, `*.hdf5`: HDF5 files

- `*.parquet`, `*.feather`: Columnar storage formats

- `*.json`: JSON files

- `*.pickle`: Python pickle files

- `*.rdata`, `*.rda`: R data files

If `raw = TRUE`, it also ignores common data directories:

- `data-raw/`, `data/raw/`: Raw data

- `data/interim/`: Intermediate processed data

- `data/processed/`: Final processed data

- `data/external/`: Data from external sources

## See also

[`dk_template_ignore_raw_data()`](dk_template_ignore_raw_data.md) for
raw data directories only &
[`dk_template_ignore_common()`](dk_template_ignore_common.md) for a more
comprehensive template

Other dockerignore template functions:
[`dk_template_ignore_common()`](dk_template_ignore_common.md),
[`dk_template_ignore_editor()`](dk_template_ignore_editor.md),
[`dk_template_ignore_git()`](dk_template_ignore_git.md),
[`dk_template_ignore_node()`](dk_template_ignore_node.md),
[`dk_template_ignore_os()`](dk_template_ignore_os.md),
[`dk_template_ignore_packrat()`](dk_template_ignore_packrat.md),
[`dk_template_ignore_python()`](dk_template_ignore_python.md),
[`dk_template_ignore_r()`](dk_template_ignore_r.md),
[`dk_template_ignore_raw_data()`](dk_template_ignore_raw_data.md),
[`dk_template_ignore_renv()`](dk_template_ignore_renv.md)

## Examples

``` r
# Create a new dockerignore with data patterns
di <- dk_template_ignore_data()

# Exclude raw data directories
di <- dk_template_ignore_data(raw = FALSE)
```
