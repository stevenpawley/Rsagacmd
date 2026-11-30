#' Search for a SAGA-GIS tool by name
#'
#' Searches the tool names within a `saga` object for a text pattern and
#' returns the matching tools together with their host library, description,
#' author and parameter names.
#'
#' @param x A `saga` object, as created by [saga_gis()].
#' @param pattern A character string with a regular expression pattern to
#'   match against tool names (case-insensitive), e.g. `"terrain"`.
#'
#' @return A tibble with one row per matching tool and columns `library`,
#'   `tool`, `author`, `saga_cmd`, `parameters` (a list-column of parameter
#'   names) and `description`.
#'
#' @seealso [saga_gis()] to create the `saga` object, and [tidy()] to list all
#'   tools within a library.
#'
#' @export
#' @examples
#' \dontrun{
#' # initialize Rsagacmd
#' saga <- saga_gis()
#'
#' # search for a tool
#' search_tools(x = saga, pattern = "terrain")
#' }
search_tools <- function(x, pattern) {
  # get local environment of saga object
  libraries <- environment(x[[1]][[1]])$senv$libraries

  matches <- tibble::tibble(
    library = character(),
    tool = character(),
    author = character(),
    parameters = list(),
    description = character(),
    .rows = 0
  )

  for (lib in names(libraries)) {
    match_text <- grep(
      pattern,
      names(libraries[[lib]]),
      ignore.case = TRUE
    )

    if (length(match_text) > 0) {
      for (idx in match_text) {
        result <- list(
          library = lib,
          tool = names(libraries[[lib]])[idx],
          author = libraries[[lib]][[idx]]$author,
          saga_cmd = libraries[[lib]][[idx]]$tool_cmd,
          parameters = list(names(libraries[[lib]][[idx]]$params)),
          description = libraries[[lib]][[idx]]$description
        )

        matches <- rbind(matches, tibble::as_tibble(result))
      }
    }
  }

  matches
}
