#' Automatic search for the path to a SAGA-GIS installation
#'
#' Searches the system for the `saga_cmd` executable and returns its path. If
#' the R option `saga_cmd` is set (e.g. `options(saga_cmd = "/path/to/saga_cmd")`),
#' that path is returned directly without searching.
#'
#' @details
#' On Microsoft Windows, automatic searching will occur first in
#' 'C:/Program Files/SAGA'; 'C:/Program Files/SAGA-GIS';
#' 'C:/Program Files (x86)/SAGA-GIS'; 'C:/SAGA-GIS'; 'C:/OSGeo4W'; and
#' 'C:/OSGeo4W64'.
#'
#' On Linux, `saga_cmd` is usually included in `PATH`; if not, an automatic
#' search is performed in the '/usr/' folder.
#'
#' On macOS, since version 8.5, SAGA-GIS is available as a standalone macOS
#' app from \href{https://sourceforge.net/projects/saga-gis/}{SourceForge}. The
#' 'SAGA.app' package is searched first (assuming that it is installed in the
#' '/Applications/' folder). Other macOS locations that are searched include
#' '/usr/local/bin/' (for Homebrew installations) and within the QGIS
#' application (SAGA-GIS is bundled with the QGIS application on macOS by
#' default).
#'
#' If multiple versions of SAGA-GIS are installed on the system, the path to
#' the newest version is returned.
#'
#' @return A character with the path to the installed `saga_cmd` binary. An
#'   error is raised if no installation is found.
#'
#' @seealso [saga_gis()] to create the `saga` object, which calls this
#'   function automatically when `saga_bin` is not supplied; [saga_version()]
#'   to check the version of an installation.
#'
#' @export
#' @examples
#' \dontrun{
#' # find the saga_cmd executable on this system
#' search_saga()
#' }
search_saga <- function() {
  if (!is.null(getOption("saga_cmd"))){
    return(getOption("saga_cmd"))
  } else {
    saga_cmd <- if (nchar(Sys.which(names = "saga_cmd")) > 0) "saga_cmd" else NULL

    if (is.null(saga_cmd)) {

      # define search paths
      if (Sys.info()["sysname"] == "Windows") {
        search_paths <- c(
          "C:/Program Files/SAGA",
          "C:/Program Files/SAGA-GIS",
          "C:/Program Files (x86)/SAGA-GIS",
          "C:/SAGA-GIS",
          "C:/OSGeo4W",
          "C:/OSGeo4W64"
        )
        saga_executable <- "saga_cmd.exe"
      
      } else if (Sys.info()["sysname"] == "Linux") {
        search_paths <- c("/usr")
        saga_executable <- "saga_cmd$"
      
      } else if (Sys.info()["sysname"] == "Darwin") {
        search_paths <- c(
          "/Applications/SAGA.app/Contents/MacOS",
          "/usr/local/bin",
          "/Applications/QGIS.app/Contents/MacOS/bin"
        )

        saga_executable <- "^saga_cmd$"
      }

      # search for saga_cmd executable
      saga_cmd <- c()
      for (f in search_paths) {
        saga_cmd <- c(saga_cmd, list.files(
          path = f,
          pattern = saga_executable,
          recursive = TRUE,
          full.names = TRUE
        ))
      }
    }

    # error is saga_cmd not found
    if (length(saga_cmd) == 0) {
      rlang::abort(
        paste(
          "SAGA-GIS installation not found. Need to supply a valid path",
          "to the saga_cmd executable"
        )
      )

      return(NULL)

      # automatically use newest version if multiple installations are found
    } else if (length(saga_cmd) > 1) {
      message("Multiple installations of SAGA-GIS were found at:")
      message(paste(saga_cmd, collapse = "\n"))
      message(paste(
        "Choosing newest version. Manually specify the location when",
        "calling saga_gis() to use an older version"
      ))

      saga_cmd <- newest_saga_cmd(saga_cmd)
    }

    return(saga_cmd)
  }
}


#' Select the newest SAGA-GIS installation from multiple saga_cmd paths
#'
#' @param saga_cmd character vector of paths to saga_cmd executables.
#'
#' @return character, a single path to the newest installed SAGA-GIS version.
#'
#' @keywords internal
newest_saga_cmd <- function(saga_cmd) {
  saga_vers <- lapply(saga_cmd, function(inst) {
    vers <- tryCatch(saga_version(inst), error = function(e) NULL)

    # treat installations with an undeterminable version as the oldest
    if (is.null(vers) || length(vers) != 1 || is.na(vers)) {
      as.numeric_version("0.0.0")
    } else {
      vers
    }
  })

  # combine with c() to keep the numeric_version class, then pick the first
  # maximum so that the result is always a single path
  saga_vers <- do.call(c, saga_vers)
  saga_cmd[which(saga_vers == max(saga_vers))[1]]
}
