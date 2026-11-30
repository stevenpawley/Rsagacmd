supported_raster_formats <- c(
  `SAGA` = ".sgrd",
  `SAGA Compressed` = ".sg-grd-z",
  `GeoTIFF` = ".tif"
)


supported_vector_formats <- c(
  `ESRI Shapefile` = ".shp",
  `GeoPackage` = ".gpkg",
  `GeoJSON` = ".geojson"
)


#' List the available raster output formats
#'
#' Shows the raster formats that can be set as the default `raster_format` of
#' a `saga` object created by [saga_gis()].
#'
#' @return A tibble with columns `driver` (the format name to supply to
#'   `raster_format`) and `extension` (the file extension used).
#'
#' @seealso [saga_gis()] and [show_vector_formats()].
#'
#' @export
#'
#' @examples
#' show_raster_formats()
show_raster_formats <- function() {
  tibble::tibble(
    driver = names(supported_raster_formats),
    extension = supported_raster_formats
  )
}


#' List the available vector output formats
#'
#' Shows the vector formats that can be set as the default `vector_format` of
#' a `saga` object created by [saga_gis()].
#'
#' @return A tibble with columns `driver` (the format name to supply to
#'   `vector_format`) and `extension` (the file extension used).
#'
#' @seealso [saga_gis()] and [show_raster_formats()].
#'
#' @export
#'
#' @examples
#' show_vector_formats()
show_vector_formats <- function() {
  tibble::tibble(
    driver = names(supported_vector_formats),
    extension = supported_vector_formats
  )
}
