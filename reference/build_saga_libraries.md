# Parse the SAGA-GIS documentation into a nested list of libraries and tools

Generates the SAGA-GIS help files in a temporary directory and parses
all libraries, tools and options into a nested list. Intended to be used
internally by \[saga_env()\].

## Usage

``` r
build_saga_libraries(saga_bin, saga_vers, opt_lib = NULL)
```

## Arguments

- saga_bin:

  character, path to the saga_cmd executable.

- saga_vers:

  A \`numeric_version\` with the SAGA-GIS version.

- opt_lib:

  An optional character vector of library names to subset the parsed
  libraries to.

## Value

A nested list of libraries, tools and parameters.
