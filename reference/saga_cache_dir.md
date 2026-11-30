# Path to the directory used to cache parsed SAGA-GIS documentation

Uses the per-user cache directory from \`tools::R_user_dir()\` (R \>=
4.0.0), which \`R CMD check\` redirects to a temporary directory that is
removed afterwards. The \`RSAGACMD_CACHE_DIR\` environment variable
overrides the location (useful for tests). On R \< 4.0.0 a session
tempdir is used, so the cache simply does not persist across sessions.
Returns NULL if no writable directory is available, in which case
caching is silently disabled.

## Usage

``` r
saga_cache_dir()
```

## Value

character, path to the cache directory, or NULL.
