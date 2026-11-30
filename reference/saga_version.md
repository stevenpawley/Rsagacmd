# Return the installed version of SAGA-GIS

Runs \`saga_cmd –version\` as a system call and parses the version
number of the SAGA-GIS installation found at the given path.

## Usage

``` r
saga_version(saga_cmd)
```

## Arguments

- saga_cmd:

  The path to the \`saga_cmd\` binary, e.g. as returned by
  \[search_saga()\].

## Value

A \`numeric_version\` object with the version of SAGA-GIS found at the
\`saga_cmd\` path. An error is raised if the version cannot be
determined.

## See also

\[search_saga()\] to locate the \`saga_cmd\` executable, and
\[saga_gis()\] which uses this function internally.

## Examples

``` r
if (FALSE) { # \dontrun{
# check the version of the automatically located SAGA-GIS installation
saga_version(search_saga())
} # }
```
