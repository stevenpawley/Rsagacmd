# Summarize the libraries within a \`saga\` object as a tibble

Summarize the libraries within a \`saga\` object as a tibble

## Usage

``` r
# S3 method for class 'saga'
tidy(x, ...)
```

## Arguments

- x:

  A \`saga\` object, as created by \[saga_gis()\].

- ...:

  Additional arguments. Currently unused.

## Value

A tibble with one row per SAGA-GIS library and columns \`libraries\`,
\`description\` and \`n_tools\` (the number of tools in each library).

## See also

\[tidy.saga_library()\] and \[tidy.saga_tool()\] for the other \`tidy\`
methods, and \[search_tools()\] to search for tools by name.

## Examples

``` r
if (FALSE) { # \dontrun{
# Initialize a saga object
saga <- saga_gis()

# tidy the saga object's parameters into a tibble
tidy(saga)
} # }
```
