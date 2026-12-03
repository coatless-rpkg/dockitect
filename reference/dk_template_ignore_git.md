# Create a `dockerignore` template for Git-related files

Creates a `dockerignore` template with patterns to ignore common
Git-related files and directories.

## Usage

``` r
dk_template_ignore_git(.dockerignore = NULL)
```

## Arguments

- .dockerignore:

  Optional existing `dockerignore` object to add patterns to

## Value

A `dockerignore` object with Git-related ignore patterns

## Details

This template adds patterns to ignore common Git-related files and
directories, including:

- `.git/`: The Git repository directory

- `.gitignore`: Git ignore files

- `.gitattributes`: Git attributes file

- `.github/`: GitHub-specific files

- `.gitlab-ci.yml`: GitLab CI configuration

These files are typically not needed in a Docker image and can reduce
the build context size.

## See also

[`dk_template_ignore_common()`](dk_template_ignore_common.md) for a more
comprehensive template & [`di_add()`](di_add.md) for adding custom
patterns

Other dockerignore template functions:
[`dk_template_ignore_common()`](dk_template_ignore_common.md),
[`dk_template_ignore_data()`](dk_template_ignore_data.md),
[`dk_template_ignore_editor()`](dk_template_ignore_editor.md),
[`dk_template_ignore_node()`](dk_template_ignore_node.md),
[`dk_template_ignore_os()`](dk_template_ignore_os.md),
[`dk_template_ignore_packrat()`](dk_template_ignore_packrat.md),
[`dk_template_ignore_python()`](dk_template_ignore_python.md),
[`dk_template_ignore_r()`](dk_template_ignore_r.md),
[`dk_template_ignore_raw_data()`](dk_template_ignore_raw_data.md),
[`dk_template_ignore_renv()`](dk_template_ignore_renv.md)

## Examples

``` r
# Create a new dockerignore with Git patterns
di <- dk_template_ignore_git()
di
#> .git/
#> .gitignore
#> .gitattributes
#> .github/
#> .gitlab-ci.yml 

# Add Git patterns to an existing dockerignore
di <- dockerignore() |>
  di_add("*.log") |>
  dk_template_ignore_git()
di
#> *.log
#> .git/
#> .gitignore
#> .gitattributes
#> .github/
#> .gitlab-ci.yml 
```
