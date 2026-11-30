# Package index

## Core workflow

Create the link to SAGA-GIS and run geoprocessing tools from R.

- [`saga_gis()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_gis.md)
  : Initiate a SAGA-GIS geoprocessor object
- [`saga_execute()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_execute.md)
  : Execute a SAGA-GIS tool through the command line interface
- [`tile_geoprocessor()`](https://stevenpawley.github.io/Rsagacmd/reference/tile_geoprocessor.md)
  : Split a raster grid into tiles for tile-based processing

## Finding and inspecting tools

Locate a SAGA-GIS installation and explore the available libraries and
tools.

- [`search_saga()`](https://stevenpawley.github.io/Rsagacmd/reference/search_saga.md)
  : Automatic search for the path to a SAGA-GIS installation
- [`saga_version()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_version.md)
  : Return the installed version of SAGA-GIS
- [`search_tools()`](https://stevenpawley.github.io/Rsagacmd/reference/search_tools.md)
  : Search for a SAGA-GIS tool by name
- [`tidy(`*`<saga>`*`)`](https://stevenpawley.github.io/Rsagacmd/reference/tidy.saga.md)
  : Summarize the libraries within a \`saga\` object as a tibble
- [`tidy(`*`<saga_library>`*`)`](https://stevenpawley.github.io/Rsagacmd/reference/tidy.saga_library.md)
  : Summarize the tools within a SAGA-GIS library as a tibble
- [`tidy(`*`<saga_tool>`*`)`](https://stevenpawley.github.io/Rsagacmd/reference/tidy.saga_tool.md)
  : Summarize the parameters of a SAGA-GIS tool as a tibble
- [`print(`*`<saga_tool>`*`)`](https://stevenpawley.github.io/Rsagacmd/reference/print.saga_tool.md)
  : Print help and usage information for a SAGA-GIS tool
- [`saga_docs()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_docs.md)
  : Open the online documentation for a SAGA-GIS tool
- [`extract_tool()`](https://stevenpawley.github.io/Rsagacmd/reference/extract_tool.md)
  : Extract the internals of a \`saga_tool\` object
- [`summarize_tool_params()`](https://stevenpawley.github.io/Rsagacmd/reference/summarize_tool_params.md)
  : Summarize the parameters of a SAGA-GIS tool as a tibble

## Data handling

Pass data between R and SAGA-GIS, and use the bundled example data.

- [`read_srtm()`](https://stevenpawley.github.io/Rsagacmd/reference/read_srtm.md)
  : Load the bundled example DEM data
- [`save_object()`](https://stevenpawley.github.io/Rsagacmd/reference/save_object.md)
  : Save an R object to a file that SAGA-GIS can access
- [`show_raster_formats()`](https://stevenpawley.github.io/Rsagacmd/reference/show_raster_formats.md)
  : List the available raster output formats
- [`show_vector_formats()`](https://stevenpawley.github.io/Rsagacmd/reference/show_vector_formats.md)
  : List the available vector output formats
- [`convert_sagaext_r()`](https://stevenpawley.github.io/Rsagacmd/reference/convert_sagaext_r.md)
  : Convert a SAGA grid file extension from .sgrd to .sdat
- [`mrvbf_threshold()`](https://stevenpawley.github.io/Rsagacmd/reference/mrvbf_threshold.md)
  : Calculate the t_slope value based on DEM resolution for MRVBF

## Housekeeping

Manage the documentation cache and temporary output files.

- [`saga_clear_cache()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_clear_cache.md)
  : Remove the cached SAGA-GIS tool documentation
- [`saga_show_tmpfiles()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_show_tmpfiles.md)
  : List temporary files created by Rsagacmd
- [`saga_remove_tmpfiles()`](https://stevenpawley.github.io/Rsagacmd/reference/saga_remove_tmpfiles.md)
  : Removes temporary files created by Rsagacmd

## Package documentation

- [`Rsagacmd-package`](https://stevenpawley.github.io/Rsagacmd/reference/Rsagacmd.md)
  [`Rsagacmd`](https://stevenpawley.github.io/Rsagacmd/reference/Rsagacmd.md)
  : Rsagacmd: Linking R with the open-source SAGA-GIS software
