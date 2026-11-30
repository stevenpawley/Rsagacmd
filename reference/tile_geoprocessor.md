# Split a raster grid into tiles for tile-based processing

Splits a raster grid into tiles using the SAGA-GIS \`grid_tools\` /
tiling tool, wrapped for convenience. The tiles are saved as Rsagacmd
temporary files (unless \`file_path\` is given) and are loaded as a list
of R objects for further processing.

## Usage

``` r
tile_geoprocessor(x, grid, nx, ny, overlap = 0, file_path = NULL)
```

## Arguments

- x:

  A \`saga\` object, as created by \[saga_gis()\].

- grid:

  A path to a GDAL-supported raster to apply tiling to, or a
  \`SpatRaster\`.

- nx:

  An integer with the number of x-pixels per tile.

- ny:

  An integer with the number of y-pixels per tile.

- overlap:

  An integer with the number of overlapping pixels between tiles.
  Default = 0.

- file_path:

  An optional file path to a directory used to store the raster tiles.
  If not supplied, a temporary directory is used and the tiles are
  registered as Rsagacmd temporary files (see \[saga_show_tmpfiles()\]).

## Value

A list of \`SpatRaster\` objects (or \`stars\` objects if
\`raster_backend = "stars"\` was used in \[saga_gis()\]) representing
the tiled data.

## See also

\[saga_gis()\] to create the \`saga\` object.

## Examples

``` r
if (FALSE) { # \dontrun{
# Initialize a saga object
saga <- saga_gis()

# Generate a random DEM
dem <- saga$grid_calculus$random_terrain(radius = 15, iterations = 500)

# Return tiled version of DEM
tiles <- tile_geoprocessor(x = saga, grid = dem, nx = 20, ny = 20)
} # }
```
