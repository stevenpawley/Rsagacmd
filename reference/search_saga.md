# Automatic search for the path to a SAGA-GIS installation

Searches the system for the \`saga_cmd\` executable and returns its
path. If the R option \`saga_cmd\` is set (e.g. \`options(saga_cmd =
"/path/to/saga_cmd")\`), that path is returned directly without
searching.

## Usage

``` r
search_saga()
```

## Value

A character with the path to the installed \`saga_cmd\` binary. An error
is raised if no installation is found.

## Details

On Microsoft Windows, automatic searching will occur first in
'C:/Program Files/SAGA'; 'C:/Program Files/SAGA-GIS'; 'C:/Program Files
(x86)/SAGA-GIS'; 'C:/SAGA-GIS'; 'C:/OSGeo4W'; and 'C:/OSGeo4W64'.

On Linux, \`saga_cmd\` is usually included in \`PATH\`; if not, an
automatic search is performed in the '/usr/' folder.

On macOS, since version 8.5, SAGA-GIS is available as a standalone macOS
app from [SourceForge](https://sourceforge.net/projects/saga-gis/). The
'SAGA.app' package is searched first (assuming that it is installed in
the '/Applications/' folder). Other macOS locations that are searched
include '/usr/local/bin/' (for Homebrew installations) and within the
QGIS application (SAGA-GIS is bundled with the QGIS application on macOS
by default).

If multiple versions of SAGA-GIS are installed on the system, the path
to the newest version is returned.

## See also

\[saga_gis()\] to create the \`saga\` object, which calls this function
automatically when \`saga_bin\` is not supplied; \[saga_version()\] to
check the version of an installation.

## Examples

``` r
if (FALSE) { # \dontrun{
# find the saga_cmd executable on this system
search_saga()
} # }
```
