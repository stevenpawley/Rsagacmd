#' Return the installed version of SAGA-GIS
#'
#' Intended to be used internally by \code{\link{saga_env}}. Uses a system call
#' to saga_cmd to output version of installed SAGA-GIS on the console
#'
#' @param saga_cmd The path of the saga_cmd binary.
#'
#' @return A numeric_version with the version of SAGA-GIS found at the cmd path.
#'
#' @export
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
