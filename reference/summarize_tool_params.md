# Summarize the parameters of a SAGA-GIS tool as a tibble

Converts the internals of a \`saga_tool\` object (as returned by
\[extract_tool()\]) into a tibble describing each parameter: its name,
data type, the argument name used in R, the identifier used by the
\`saga_cmd\` command line, description, default value and available
options/constraints.

## Usage

``` r
summarize_tool_params(tool_obj)
```

## Arguments

- tool_obj:

  A nested list which constitutes the internals of a \`saga_tool\`
  object, as returned by \[extract_tool()\].

## Value

A tibble with one row per parameter and columns \`parameter\`, \`type\`,
\`argument\`, \`identifier\`, \`description\`, \`default\` and
\`available_opts\`.

## See also

\[extract_tool()\], \[tidy.saga_tool()\], and \[print.saga_tool()\].
