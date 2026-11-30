# Updates a \`parameter\` object with file paths to the R data objects.

Updates a \`parameter\` object with file paths to the R data objects.

## Usage

``` r
update_parameter_file(param, temp_path = NULL, raster_format, vector_format)
```

## Arguments

- param:

  A \`parameter\` object.

- temp_path:

  A character specifying the tempdir to use for storage (optional).

- raster_format:

  name of raster format in \`supported_raster_formats\`

- vector_format:

  file extension for vector formats in \`supported_vector_formats\`

## Value

A \`parameter\` object with an updated \`file\` attribute that refers to
the on-disk file for saga_cmd to access.
