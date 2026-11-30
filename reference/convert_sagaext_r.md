# Convert a SAGA grid file extension from .sgrd to .sdat

The R raster/terra libraries expect to read and write SAGA grid formats
using the '.sdat' file extension, whereas SAGA-GIS itself uses '.sgrd'.
This helper rewrites the extension so that SAGA outputs can be read back
into R.

## Usage

``` r
convert_sagaext_r(fp)
```

## Arguments

- fp:

  A character vector of file paths with a '.sgrd' extension.

## Value

A character vector of the same file paths with the extension replaced by
'.sdat'.

## Examples

``` r
convert_sagaext_r("my_grid.sgrd")
#> [1] "my_grid.sdat"
```
