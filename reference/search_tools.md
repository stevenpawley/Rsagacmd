# Search for a SAGA-GIS tool by name

Searches the tool names within a \`saga\` object for a text pattern and
returns the matching tools together with their host library,
description, author and parameter names.

## Usage

``` r
search_tools(x, pattern)
```

## Arguments

- x:

  A \`saga\` object, as created by \[saga_gis()\].

- pattern:

  A character string with a regular expression pattern to match against
  tool names (case-insensitive), e.g. \`"terrain"\`.

## Value

A tibble with one row per matching tool and columns \`library\`,
\`tool\`, \`author\`, \`saga_cmd\`, \`parameters\` (a list-column of
parameter names) and \`description\`.

## See also

\[saga_gis()\] to create the \`saga\` object, and \[tidy()\] to list all
tools within a library.

## Examples

``` r
if (FALSE) { # \dontrun{
# initialize Rsagacmd
saga <- saga_gis()

# search for a tool
search_tools(x = saga, pattern = "terrain")
} # }
```
