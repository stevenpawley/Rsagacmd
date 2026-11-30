# Updates a \`parameters\` object with file paths to the R data objects.

Updates a \`parameters\` object with file paths to the R data objects.

## Usage

``` r
update_parameters_file(params, temp_path = NULL, raster_format, vector_format)
```

## Arguments

- params:

  A \`parameters\` object.

- temp_path:

  A character specifying the tempdir to use for storage (optional).

- raster_format:

  file extension for raster formats

- vector_format:

  file extension for vector formats

## Value

A \`parameters\` object with updated \`file\` attributes that refers to
the on-disk file for saga_cmd to access.
