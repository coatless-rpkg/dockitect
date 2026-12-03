# Package index

## Package Overview

Introduction to the dockitect package and its core concepts

- [`dockitect`](dockitect-package.md)
  [`dockitect-package`](dockitect-package.md) : dockitect: Create and
  Validate 'Dockerfiles' Programmatically

## Core Dockerfile Functions

Essential functions for creating and managing Dockerfiles

- [`dockerfile()`](dockerfile.md) :

  Create a new `dockerfile` object

- [`is_dockerfile()`](is_dockerfile.md) :

  Test if an object is a `dockerfile`

- [`has_instruction()`](has_instruction.md) : Check if a dockerfile has
  a specific instruction

- [`check_dockerfile()`](check_dockerfile.md) :

  Ensure an object is a `dockerfile`

- [`print(`*`<dockerfile>`*`)`](print.dockerfile.md) :

  Print method for `dockerfile` objects

## Creating Dockerfile Instructions

Functions for adding different Docker instructions to a Dockerfile

- [`dfi_add()`](dfi_add.md) :

  Add an `ADD` instruction to a `dockerfile`

- [`dfi_arg()`](dfi_arg.md) :

  Add an `ARG` instruction to a `dockerfile`

- [`dfi_cmd()`](dfi_cmd.md) :

  Add a `CMD` instruction to a `dockerfile`

- [`dfi_copy()`](dfi_copy.md) :

  Add a `COPY` instruction to a `dockerfile`

- [`dfi_entrypoint()`](dfi_entrypoint.md) :

  Add an `ENTRYPOINT` instruction to a `dockerfile`

- [`dfi_env()`](dfi_env.md) :

  Add an `ENV` instruction to a dockerfile

- [`dfi_expose()`](dfi_expose.md) :

  Add an `EXPOSE` instruction to a `dockerfile`

- [`dfi_from()`](dfi_from.md) :

  Add a `FROM` instruction to a `dockerfile`

- [`dfi_healthcheck()`](dfi_healthcheck.md) :

  Add a `HEALTHCHECK` instruction to a `dockerfile`

- [`dfi_label()`](dfi_label.md) :

  Add a `LABEL` instruction to a `dockerfile`

- [`dfi_maintainer()`](dfi_maintainer.md) :

  Add a `MAINTAINER` instruction to a `dockerfile` (deprecated)

- [`dfi_onbuild()`](dfi_onbuild.md) :

  Add an `ONBUILD` instruction to a `dockerfile`

- [`dfi_run()`](dfi_run.md) :

  Add a `RUN` instruction to a `dockerfile`

- [`dfi_shell()`](dfi_shell.md) :

  Add a `SHELL` instruction to a `dockerfile`

- [`dfi_stopsignal()`](dfi_stopsignal.md) :

  Add a `STOPSIGNAL` instruction to a `dockerfile`

- [`dfi_user()`](dfi_user.md) :

  Add a `USER` instruction to a `dockerfile`

- [`dfi_volume()`](dfi_volume.md) :

  Add a `VOLUME` instruction to a `dockerfile`

- [`dfi_workdir()`](dfi_workdir.md) :

  Add a `WORKDIR` instruction to a `dockerfile`

## Dockerfile Input/Output

Functions for reading and writing Dockerfiles

- [`read_dockerfile()`](read_dockerfile.md) : Read a Dockerfile from a
  file

- [`write_dockerfile()`](write_dockerfile.md) :

  Write a `dockerfile` to a file

## Dockerfile Modification

Functions for modifying Dockerfiles

- [`dfm_add_line()`](dfm_add_line.md) :

  Add a line to a `dockerfile` at a specific position

- [`dfm_group_similar()`](dfm_group_similar.md) :

  Group similar instructions in a `dockerfile`

- [`dfm_move_line()`](dfm_move_line.md) :

  Move a line in a `dockerfile`

- [`dfm_remove_line()`](dfm_remove_line.md) :

  Remove a line from a `dockerfile`

- [`dfm_replace_line()`](dfm_replace_line.md) :

  Replace a line in a `dockerfile`

- [`dfm_sort_by_instruction()`](dfm_sort_by_instruction.md) :

  Sort instructions in a `dockerfile` by type

## Core Dockerignore Functions

Essential functions for creating and managing .dockerignore files

- [`dockerignore()`](dockerignore.md) :

  Create a new `dockerignore` object

- [`is_dockerignore()`](is_dockerignore.md) : Test if an object is a
  dockerignore

- [`check_dockerignore()`](check_dockerignore.md) :

  Ensure an object is a `dockerignore`

- [`print(`*`<dockerignore>`*`)`](print.dockerignore.md) : Print method
  for dockerignore objects

- [`c(`*`<dockerignore>`*`)`](c.dockerignore.md) :

  Combine multiple `dockerignore` objects

## Dockerignore Pattern Instruction Management

Functions for adding and removing patterns in .dockerignore files

- [`di_add()`](di_add.md) : Add patterns to a dockerignore object

- [`di_remove()`](di_remove.md) :

  Remove patterns from a `dockerignore` object

- [`di_replace()`](di_replace.md) : Replace patterns in a dockerignore
  object

## Dockerignore Input/Output

Functions for reading and writing .dockerignore files

- [`read_dockerignore()`](read_dockerignore.md) :

  Read a **.dockerignore** file

- [`write_dockerignore()`](write_dockerignore.md) :

  Write a `dockerignore` object to a file

## Dockerfile Generation from Environments

Functions for generating Dockerfiles from various sources

- [`dk_from_description()`](dk_from_description.md) :

  Create a `dockerfile` from a **DESCRIPTION** file

- [`dk_from_renv()`](dk_from_renv.md) :

  Create a `dockerfile` from an **renv.lock** file

- [`dk_from_script()`](dk_from_script.md) :

  Create a `dockerfile` from an R script

- [`dk_from_session()`](dk_from_session.md) :

  Create a `dockerfile` from the current R session

- [`dk_add_sysreqs()`](dk_add_sysreqs.md) :

  Add system requirements for R packages to a `dockerfile`

## Dockerfile Templates

Ready-to-use templates for common R container scenarios

- [`dk_template_base()`](dk_template_base.md) : Create a base R
  dockerfile template
- [`dk_template_shiny()`](dk_template_shiny.md) : Create a Shiny app
  dockerfile template
- [`dk_template_plumber()`](dk_template_plumber.md) : Create a Plumber
  API dockerfile template
- [`dk_register_template()`](dk_register_template.md) : Register a
  custom dockerfile template
- [`dk_template_custom()`](dk_template_custom.md) : Create a dockerfile
  from a custom template

## Dockerignore Templates

Ready-to-use templates for common .dockerignore patterns

- [`dk_template_ignore_common()`](dk_template_ignore_common.md) :

  Create a `dockerignore` template for common ignore patterns

- [`dk_template_ignore_data()`](dk_template_ignore_data.md) :

  Create a `dockerignore` template for data-related files

- [`dk_template_ignore_editor()`](dk_template_ignore_editor.md) : Create
  a dockerignore template for editor-related files

- [`dk_template_ignore_git()`](dk_template_ignore_git.md) :

  Create a `dockerignore` template for Git-related files

- [`dk_template_ignore_node()`](dk_template_ignore_node.md) :

  Create a `dockerignore` template for Node.js/JavaScript projects

- [`dk_template_ignore_os()`](dk_template_ignore_os.md) :

  Create a `dockerignore` template for OS-related files

- [`dk_template_ignore_packrat()`](dk_template_ignore_packrat.md) :

  Create a `dockerignore` template for
  [packrat](https://github.com/rstudio/packrat)-related files

- [`dk_template_ignore_python()`](dk_template_ignore_python.md) :

  Create a `dockerignore` template for Python projects

- [`dk_template_ignore_r()`](dk_template_ignore_r.md) :

  Create a `dockerignore` template for R-related files

- [`dk_template_ignore_raw_data()`](dk_template_ignore_raw_data.md) :

  Create a `dockerignore` template for raw data directories

- [`dk_template_ignore_renv()`](dk_template_ignore_renv.md) :

  Create a dockerignore template for
  [renv](https://rstudio.github.io/renv/)-related files

## Utility Functions

Helper functions for working with Docker environments

- [`determine_package_manager()`](determine_package_manager.md) :
  Determine the package manager from a base image
- [`determine_linux_distribution()`](determine_linux_distribution.md) :
  Determine the Linux Distribution from a base image
- [`map_to_sysreqs_platform()`](map_to_sysreqs_platform.md) : Map
  package manager to sysreqs platform
- [`generate_pkg_install_cmd()`](generate_pkg_install_cmd.md) : Generate
  package installation commands for different package managers
