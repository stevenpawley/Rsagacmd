# Open the online documentation for a SAGA-GIS tool

Constructs the URL of the tool's documentation page on the SAGA-GIS
SourceForge website, matching the installed SAGA-GIS version, and opens
it in the default web browser. In non-interactive sessions the URL is
messaged instead.

## Usage

``` r
saga_docs(saga_tool)
```

## Arguments

- saga_tool:

  A \`saga_tool\` object, i.e. one tool function within a \`saga\`
  object, e.g. \`saga\$ta_morphometry\$slope_aspect_curvature\`.

## Value

\`NULL\`, invisibly. Called for the side effect of opening the
documentation page in a browser.

## See also

\[print.saga_tool()\] to display the tool's parameters in the console.

## Examples

``` r
if (FALSE) { # \dontrun{
library(Rsagacmd)

saga <- saga_gis()

saga_docs(saga$ta_morphometry$slope_aspect_curvature)
} # }
```
