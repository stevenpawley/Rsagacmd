# Print help and usage information for a SAGA-GIS tool

Displays the library and tool name, author and description, followed by
a tibble of the tool's parameters: the parameter name, the argument name
used by Rsagacmd, the identifier used by the SAGA-GIS command line, and
additional descriptions, defaults and options/constraints.

## Usage

``` r
# S3 method for class 'saga_tool'
print(x, ...)
```

## Arguments

- x:

  A \`saga_tool\` object, i.e. one tool function within a \`saga\`
  object, e.g. \`saga\$ta_morphometry\$slope_aspect_curvature\`.

- ...:

  Additional arguments passed to print. Currently not used.

## Value

\`x\`, invisibly. Called for its side effect of printing to the console.

## See also

\[tidy.saga_tool()\] to get the parameter table as a tibble without
printing, and \[saga_docs()\] to open the tool's online documentation.

## Examples

``` r
if (FALSE) { # \dontrun{
# Initialize a saga object
saga <- saga_gis()

# Display usage information on a tool
print(saga$ta_morphometry$slope_aspect_curvature)

# Or simply:
saga$ta_morphometry$slope_aspect_curvature
} # }
```
