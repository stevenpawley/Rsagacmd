# List the available raster output formats

Shows the raster formats that can be set as the default
\`raster_format\` of a \`saga\` object created by \[saga_gis()\].

## Usage

``` r
show_raster_formats()
```

## Value

A tibble with columns \`driver\` (the format name to supply to
\`raster_format\`) and \`extension\` (the file extension used).

## See also

\[saga_gis()\] and \[show_vector_formats()\].

## Examples

``` r
show_raster_formats()
#> # A tibble: 3 × 2
#>   driver          extension
#>   <chr>           <chr>    
#> 1 SAGA            .sgrd    
#> 2 SAGA Compressed .sg-grd-z
#> 3 GeoTIFF         .tif     
```
