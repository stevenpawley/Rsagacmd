# Read a semi-colon separated list of vector data sets that are output by saga_cmd

Read a semi-colon separated list of vector data sets that are output by
saga_cmd

## Usage

``` r
read_shapes_list(x, vector_backend)
```

## Arguments

- x:

  list, a \`parameter\` object that was created by the \`create_tool\`
  function for a "Shapes list" output of a SAGA-GIS tool.

- vector_backend:

  character for vector backend to use.

## Value

list, containing multiple \`sf\` or \`SpatVector\` objects.
