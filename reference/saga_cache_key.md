# Hash the components that identify a cache entry to a file-safe name

The package version is part of the key so that caches written by older
versions of Rsagacmd are never reused.

## Usage

``` r
saga_cache_key(saga_bin, saga_vers, opt_lib)
```

## Arguments

- saga_bin:

  character, path to the saga_cmd executable.

- saga_vers:

  A \`numeric_version\` with the SAGA-GIS version.

- opt_lib:

  character vector of library names, or NULL.

## Value

character, an md5 hash.
