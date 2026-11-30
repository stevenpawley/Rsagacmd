# Summarize the parameters of a SAGA-GIS tool as a tibble

Summarize the parameters of a SAGA-GIS tool as a tibble

## Usage

``` r
# S3 method for class 'saga_tool'
tidy(x, ...)
```

## Arguments

- x:

  A \`saga_tool\` object, i.e. one tool function within a \`saga\`
  object, e.g. \`saga\$ta_morphometry\$slope_aspect_curvature\`.

- ...:

  Additional arguments. Currently unused.

## Value

A tibble with one row per parameter, describing the parameter name, the
identifier used by the \`saga_cmd\` command line tool, the equivalent
argument name used by Rsagacmd, and other options and descriptions.

## See also

\[print.saga_tool()\] to print the same information to the console, and
\[tidy.saga()\] / \[tidy.saga_library()\] for the other \`tidy\`
methods.

## Examples

``` r
if (FALSE) { # \dontrun{
# Initialize a saga object
saga <- saga_gis()

# tidy the tools parameters into a tibble
tidy(saga$ta_morphometry$slope_aspect_curvature)
} # }
```
