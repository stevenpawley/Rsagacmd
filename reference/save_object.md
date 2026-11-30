# Save an R object to a file that SAGA-GIS can access

Generic with methods that write in-memory R objects to disk in a format
that the SAGA-GIS command line tool can read. Rsagacmd calls these
methods internally to automatically pass data to SAGA-GIS during
geoprocessing, but they are exported so the conversion can also be done
explicitly.

## Usage

``` r
save_object(x, ...)
```

## Arguments

- x:

  An R object to save to file.

- ...:

  Other parameters such as the temporary directory (\`temp_path\`) or
  the \`vector_format\`/\`raster_format\` used to write spatial datasets
  to file.

## Value

A character that specifies the file path to where the R object was
saved.

## Details

Methods are provided for the common spatial and tabular classes:
\`SpatRaster\`, \`stars\`, \`sf\`, \`SpatVector\`, \`SpatVectorProxy\`,
the \`sp\` classes (\`SpatialPointsDataFrame\`,
\`SpatialLinesDataFrame\`, \`SpatialPolygonsDataFrame\`),
\`data.frame\`, \`character\` (treated as file paths) and \`list\`.
Spatial objects are written to a temporary file in the requested
\`vector_format\`/\`raster_format\`; character input is assumed to
already be a file path and is passed through (multiple paths are joined
with \`";"\`).

## See also

\[saga_gis()\] for the \`raster_format\` and \`vector_format\` settings
used when passing data to SAGA-GIS.

## Examples

``` r
if (FALSE) { # \dontrun{
library(Rsagacmd)
library(terra)

# save an in-memory raster to a temporary file that saga_cmd can read
save_object(read_srtm())
} # }
```
