#' Return the installed version of SAGA-GIS
#'
#' Runs `saga_cmd --version` as a system call and parses the version number of
#' the SAGA-GIS installation found at the given path.
#'
#' @param saga_cmd The path to the `saga_cmd` binary, e.g. as returned by
#'   [search_saga()].
#'
#' @return A `numeric_version` object with the version of SAGA-GIS found at
#'   the `saga_cmd` path. An error is raised if the version cannot be
#'   determined.
#'
#' @seealso [search_saga()] to locate the `saga_cmd` executable, and
#'   [saga_gis()] which uses this function internally.
#'
#' @export
#' @examples
#' \dontrun{
#' # check the version of the automatically located SAGA-GIS installation
#' saga_version(search_saga())
#' }
saga_version <- function(saga_cmd) {
  saga_vers <- system(paste(shQuote(saga_cmd), "--version"), intern = TRUE)[1]

  # match versions with multi-digit components (e.g. SAGA-GIS 10.x), otherwise
  # "10.0.1" would be matched as "0.0.1"
  saga_vers <- regmatches(
    x = saga_vers,
    m = regexpr("[[:digit:]]+[.][[:digit:]]+[.][[:digit:]]+", saga_vers)
  )
  saga_vers <- trimws(saga_vers)

  if (length(saga_vers) == 0 || is.na(saga_vers)) {
    rlang::abort(
      paste(
        "Could not determine the SAGA-GIS version of the executable at:",
        shQuote(saga_cmd)
      )
    )
  }

  as.numeric_version(saga_vers)
}
