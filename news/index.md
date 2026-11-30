# Changelog

## Rsagacmd (development version)

- Added a “Get started with Rsagacmd” vignette, which is also published
  as an article on the pkgdown site.
- Documentation, README and vignette examples now use the base R pipe
  (`|>`) instead of `%>%`, so they no longer require the magrittr or
  dplyr packages. `dplyr` was removed from `Suggests`, and the minimum R
  version is now R (\>= 4.1).

## Rsagacmd 0.5.0

- Added support for TIN (Triangulated Irregular Network) data. TIN
  parameters are now recognized (feature `"TIN"`), automatic temporary
  TIN outputs use the vector format extension, and TIN outputs are read
  back as `sf` objects (SAGA stores TINs as 3D vector files,
  e.g. shapefile/GeoPackage). The `tin_viewer` library remains excluded.

- Tool arguments are now validated against the parameter constraints
  parsed from the SAGA-GIS documentation (numeric range, integer, choice
  and boolean checks) before `saga_cmd` is executed, aborting with a
  clear error naming the offending argument when a value is invalid.

- Messages and warnings (unknown arguments, non-zero `saga_cmd` exit
  status, constraint violations) are now styled with the `crayon`
  package (added to Suggests) when color output is supported, and remain
  plain text otherwise (e.g. during `R CMD check`).

- Added a `NEWS.md` file to track changes to the package.

- [`saga_gis()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_gis.md)
  now caches the parsed SAGA-GIS tool documentation in the per-user
  cache directory (`tools::R_user_dir("Rsagacmd", "cache")`, override
  with the `RSAGACMD_CACHE_DIR` environment variable) so that repeated
  calls are much faster. Controlled by the new `use_cache` and `refresh`
  arguments, and the cache can be deleted with the new
  [`saga_clear_cache()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_clear_cache.md)
  function. During `R CMD check` the cache location is redirected to a
  temporary directory, so no files are left on CRAN servers.

- Updated the SAGA search path on Windows to look in the new “C:/Program
  Files/SAGA” default installation directory

- Updated GitHub action workflows to replace deprecated
  `actions/checkout@v2` with `actions/checkout@v4` and
  `actions/cache@v2` with `actions/cache@v4`.

- [`saga_execute()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_execute.md)
  now treats any non-zero exit status from `saga_cmd` (not just status
  1, and including termination by a signal) as an error, and the error
  message reports the exit status, library and tool. `saga_cmd` error
  output is also split so that each `[Error]` block prints on its own
  line.

- [`saga_execute()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_execute.md)
  now raises a warning when an argument name does not match any of the
  SAGA-GIS tool’s parameters (e.g. a typo), instead of silently ignoring
  it.

- Fixed
  [`search_saga()`](https://stevenpawley.github.io/Rsagacmd/reference/search_saga.md)
  failing when multiple SAGA-GIS installations are found: the newest
  version is now selected correctly and a single path is always
  returned.
  [`saga_gis()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_gis.md)
  also raises a clear error if a vector of `saga_bin` paths is supplied
  instead of a single path.

- Fixed
  [`saga_version()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_version.md)
  mis-parsing SAGA-GIS versions with a two-digit major version
  (e.g. 10.0.1 was parsed as 0.0.1), and it now raises a clear error
  when the version cannot be determined from the `saga_cmd --version`
  output.

- [`read_output()`](https://stevenpawley.github.io/Rsagacmd/reference/read_output.md)
  now loads “Shapes list” and “Table list” tool outputs (previously
  these were silently dropped from the results even when output file
  paths were explicitly specified), and
  [`check_output_format()`](https://stevenpawley.github.io/Rsagacmd/reference/check_output_format.md)
  now reports the correct `vector_format` setting and offending file
  extension for “Shapes list” outputs.
