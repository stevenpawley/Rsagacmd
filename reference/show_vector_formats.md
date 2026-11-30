# List the available vector output formats

Shows the vector formats that can be set as the default
\`vector_format\` of a \`saga\` object created by \[saga_gis()\].

## Usage

``` r
show_vector_formats()
```

## Value

A tibble with columns \`driver\` (the format name to supply to
\`vector_format\`) and \`extension\` (the file extension used).

## See also

\[saga_gis()\] and \[show_raster_formats()\].

## Examples

``` r
show_vector_formats()
#> # A tibble: 3 × 2
#>   driver         extension
#>   <chr>          <chr>    
#> 1 ESRI Shapefile .shp     
#> 2 GeoPackage     .gpkg    
#> 3 GeoJSON        .geojson 
```
