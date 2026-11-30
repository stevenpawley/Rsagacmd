# Summarize the tools within a SAGA-GIS library as a tibble

Summarize the tools within a SAGA-GIS library as a tibble

## Usage

``` r
# S3 method for class 'saga_library'
tidy(x, ...)
```

## Arguments

- x:

  A \`saga_library\` object, i.e. one library within a \`saga\` object,
  e.g. \`saga\$ta_morphometry\`.

- ...:

  Additional arguments. Currently unused.

## Value

A tibble with one row per tool and columns \`tools\`, \`description\`
and \`author\`.

## See also

\[tidy.saga()\] and \[tidy.saga_tool()\] for the other \`tidy\` methods,
and \[search_tools()\] to search for tools by name.

## Examples

``` r
if (FALSE) { # \dontrun{
# Initialize a saga object
saga <- saga_gis()

# tidy the library's parameters into a tibble
tidy(saga$climate_tools)
} # }
```
