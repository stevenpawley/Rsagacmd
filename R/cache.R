#' Remove the cached SAGA-GIS tool documentation
#'
#' `saga_gis()` caches the parsed SAGA-GIS tool libraries to speed up
#' subsequent calls. The cache is stored in the per-user cache directory
#' (`tools::R_user_dir("Rsagacmd", "cache")`, or the directory given by the
#' `RSAGACMD_CACHE_DIR` environment variable if that is set). During
#' `R CMD check` this location is redirected to a temporary directory that is
#' removed afterwards, so no files are left on CRAN servers. Use this function
#' to delete the cached files from your own computer.
#'
#' @return Nothing is returned.
#'
#' @seealso [saga_gis()] for the `use_cache` and `refresh` arguments that
#'   control caching.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Remove all cached SAGA-GIS documentation
#' saga_clear_cache()
#' }
saga_clear_cache <- function() {
  dir <- saga_cache_dir()

  if (is.null(dir)) {
    return(invisible(FALSE))
  }

  unlink(list.files(dir, full.names = TRUE))
  invisible(TRUE)
}


#' Path to the directory used to cache parsed SAGA-GIS documentation
#'
#' Uses the per-user cache directory from `tools::R_user_dir()` (R >= 4.0.0),
#' which `R CMD check` redirects to a temporary directory that is removed
#' afterwards. The `RSAGACMD_CACHE_DIR` environment variable overrides the
#' location (useful for tests). On R < 4.0.0 a session tempdir is used, so the
#' cache simply does not persist across sessions. Returns NULL if no writable
#' directory is available, in which case caching is silently disabled.
#'
#' @return character, path to the cache directory, or NULL.
#'
#' @keywords internal
saga_cache_dir <- function() {
  tryCatch(
    {
      env_dir <- Sys.getenv("RSAGACMD_CACHE_DIR")

      if (nzchar(env_dir)) {
        dir <- env_dir
      } else if (getRversion() >= "4.0.0") {
        dir <- tools::R_user_dir("Rsagacmd", "cache")
      } else {
        dir <- file.path(tempdir(), "Rsagacmd-cache")
      }

      if (!dir.exists(dir)) {
        suppressWarnings(dir.create(dir, recursive = TRUE))
      }

      if (!dir.exists(dir)) {
        return(NULL)
      }

      dir
    },
    error = function(e) NULL
  )
}


#' Hash the components that identify a cache entry to a file-safe name
#'
#' The package version is part of the key so that caches written by older
#' versions of Rsagacmd are never reused.
#'
#' @param saga_bin character, path to the saga_cmd executable.
#' @param saga_vers A `numeric_version` with the SAGA-GIS version.
#' @param opt_lib character vector of library names, or NULL.
#'
#' @return character, an md5 hash.
#'
#' @keywords internal
saga_cache_key <- function(saga_bin, saga_vers, opt_lib) {
  key <- paste(
    as.character(utils::packageVersion("Rsagacmd")),
    saga_bin,
    as.character(saga_vers),
    paste(sort(opt_lib), collapse = ","),
    sep = "|"
  )

  f <- tempfile()
  writeLines(key, f)
  unname(tools::md5sum(f))
}


#' Read parsed SAGA-GIS libraries from the cache
#'
#' @param key character, the cache key from `saga_cache_key()`.
#'
#' @return the cached libraries list, or NULL if there is no valid cache entry.
#'
#' @keywords internal
read_saga_cache <- function(key) {
  tryCatch(
    {
      dir <- saga_cache_dir()

      if (is.null(dir)) {
        return(NULL)
      }

      f <- file.path(dir, paste0(key, ".rds"))

      if (file.exists(f)) {
        return(readRDS(f))
      }

      NULL
    },
    error = function(e) NULL
  )
}


#' Write parsed SAGA-GIS libraries to the cache
#'
#' @param key character, the cache key from `saga_cache_key()`.
#' @param libraries the parsed libraries list to cache.
#'
#' @return invisible logical, whether the cache entry was written.
#'
#' @keywords internal
write_saga_cache <- function(key, libraries) {
  tryCatch(
    {
      dir <- saga_cache_dir()

      if (is.null(dir)) {
        return(invisible(FALSE))
      }

      saveRDS(libraries, file.path(dir, paste0(key, ".rds")))
      invisible(TRUE)
    },
    error = function(e) invisible(FALSE)
  )
}
