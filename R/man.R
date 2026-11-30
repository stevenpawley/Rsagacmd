#' Open the online documentation for a SAGA-GIS tool
#'
#' Constructs the URL of the tool's documentation page on the SAGA-GIS
#' SourceForge website, matching the installed SAGA-GIS version, and opens it
#' in the default web browser. In non-interactive sessions the URL is messaged
#' instead.
#'
#' @param saga_tool A `saga_tool` object, i.e. one tool function within a
#'   `saga` object, e.g. `saga$ta_morphometry$slope_aspect_curvature`.
#'
#' @return `NULL`, invisibly. Called for the side effect of opening the
#'   documentation page in a browser.
#'
#' @seealso [print.saga_tool()] to display the tool's parameters in the
#'   console.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' library(Rsagacmd)
#'
#' saga <- saga_gis()
#'
#' saga_docs(saga$ta_morphometry$slope_aspect_curvature)
#' }
saga_docs <- function(saga_tool) {
  env <- environment(saga_tool)
  version <- env$senv$saga_vers
  library <- attr(saga_tool, "lib")
  tool_name <- attr(saga_tool, "tool")
  html_page <- env$senv$libraries[[library]][[tool_name]]$html_file
  
  base_url <- "https://saga-gis.sourceforge.io/saga_tool_doc"
  doc_url <- paste(base_url, version, html_page, sep = "/")

  if (interactive()) {
    utils::browseURL(doc_url)
  } else {
    message(
      paste(
        "Session is not interactive - browser cannot be used",
        "Documentation page is accessible at:",
        doc_url,
        sep = "\n"
      )
    )
  }
}
