# Execute a SAGA-GIS tool through the command line interface

Runs a single SAGA-GIS tool via the \`saga_cmd\` executable. This is the
workhorse called by every dynamically generated tool function in a
\`saga\` object (e.g.
\`saga\$ta_morphometry\$slope_aspect_curvature()\`), and is exported so
that advanced users can call a tool directly by library and tool name.

## Usage

``` r
saga_execute(
  lib,
  tool,
  senv,
  .intern = NULL,
  .all_outputs = NULL,
  .verbose = NULL,
  ...
)
```

## Arguments

- lib:

  A character specifying the name of the SAGA-GIS library to execute,
  e.g. \`"ta_morphometry"\`.

- tool:

  A character specifying the name of the SAGA-GIS tool to execute, e.g.
  \`"slope_aspect_curvature"\`.

- senv:

  A saga environment object, as created by \[saga_gis()\].

- .intern:

  A logical specifying whether to load the outputs from the SAGA-GIS
  geoprocessing operation as an R object. Overrides the \`intern\`
  setting of the \`saga\` object.

- .all_outputs:

  A logical to specify whether to automatically output all results from
  the selected SAGA tool and load them as R objects (default = TRUE). If
  \`.all_outputs = FALSE\` then the file paths to store the tool's
  results will have to be manually specified in the arguments. Overrides
  the \`all_outputs\` setting of the \`saga\` object.

- .verbose:

  Option to output all messages during the execution of \`saga_cmd\`.
  Overrides the saga environment setting.

- ...:

  Named arguments and values for the SAGA-GIS tool, using the lowercase
  argument names of the generated tool functions, e.g. \`dem = my_dem,
  radius = 3\`.

## Value

The output of the SAGA-GIS tool loaded as an R object (a \`SpatRaster\`,
\`sf\`/\`SpatVector\`, tibble, or a named list of these when the tool
returns multiple outputs). If \`.intern = FALSE\`, the file paths of the
outputs are returned instead.

## See also

\[saga_gis()\] to create the \`saga\` object whose tool functions call
this function internally.

## Examples

``` r
if (FALSE) { # \dontrun{
library(Rsagacmd)

saga <- saga_gis()
senv <- environment(saga[[1]][[1]])$senv

# call a tool directly by library and tool name
saga_execute(
  lib = "ta_morphometry",
  tool = "slope_aspect_curvature",
  senv = senv,
  dem = read_srtm()
)
} # }
```
