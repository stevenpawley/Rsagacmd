# Calculate the t_slope value based on DEM resolution for MRVBF

Calculates the \`t_slope\` threshold for the Multiresolution Index of
Valley Bottom Flatness (MRVBF; Gallant and Dowling, 2003) based on the
input DEM resolution. MRVBF identifies valley bottoms by classifying
slope angle and ranking elevation with respect to the surrounding
topography across a range of DEM resolutions. The MRVBF algorithm was
developed using a 25 m DEM, so if the input DEM has a different
resolution then the slope threshold \`t_slope\` needs to be adjusted
from its default value of 16 in order to maintain the relationship
between slope and DEM resolution. This function provides a convenient
way to perform that calculation.

## Usage

``` r
mrvbf_threshold(res)
```

## Arguments

- res:

  Numeric, the DEM resolution (pixel size, in the same units used to
  develop the original algorithm, e.g. metres).

## Value

Numeric, the \`t_slope\` value to use for MRVBF with a DEM of resolution
\`res\`.

## References

Gallant, J.C., Dowling, T.I. (2003). A multiresolution index of valley
bottom flatness for mapping depositional areas. \*Journal of
Hydrology\*, 272(1-4), 107-127.

## Examples

``` r
mrvbf_threshold(res = 10)
#> [1] 27.9632
```
