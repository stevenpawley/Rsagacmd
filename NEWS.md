# Rsagacmd 0.5.0

* Added a `NEWS.md` file to track changes to the package.
* `saga_gis()` now caches the parsed SAGA-GIS tool documentation in the
per-user cache directory (`tools::R_user_dir("Rsagacmd", "cache")`, override
with the `RSAGACMD_CACHE_DIR` environment variable) so that repeated calls are
much faster. Controlled by the new `use_cache` and `refresh` arguments, and the
cache can be deleted with the new `saga_clear_cache()` function. During
`R CMD check` the cache location is redirected to a temporary directory, so no
files are left on CRAN servers.
* Updated the SAGA search path on Windows to look in the new "C:/Program Files/SAGA" 
default installation directory
* Updated GitHub action workflows to replace deprecated `actions/checkout@v2`
with `actions/checkout@v4` and `actions/cache@v2` with `actions/cache@v4`.
* `saga_execute()` now treats any non-zero exit status from `saga_cmd` (not just
status 1, and including termination by a signal) as an error, and the error
message reports the exit status, library and tool.
* `saga_execute()` now raises a warning when an argument name does not match any
of the SAGA-GIS tool's parameters (e.g. a typo), instead of silently ignoring it.
* Fixed `search_saga()` failing when multiple SAGA-GIS installations are found:
the newest version is now selected correctly and a single path is always
returned. `saga_gis()` also raises a clear error if a vector of `saga_bin` paths
is supplied instead of a single path.
* Fixed `saga_version()` mis-parsing SAGA-GIS versions with a two-digit major
version (e.g. 10.0.1 was parsed as 0.0.1), and it now raises a clear error when
the version cannot be determined from the `saga_cmd --version` output.
* `read_output()` now loads "Shapes list" and "Table list" tool outputs
(previously these were silently dropped from the results even when output file
paths were explicitly specified), and `check_output_format()` now reports the
correct `vector_format` setting and offending file extension for "Shapes list"
outputs.
