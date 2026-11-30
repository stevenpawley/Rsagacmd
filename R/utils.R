#' Calculate the t_slope value based on DEM resolution for MRVBF
#'
#' Calculates the `t_slope` threshold for the Multiresolution Index of Valley
#' Bottom Flatness (MRVBF; Gallant and Dowling, 2003) based on the input DEM
#' resolution. MRVBF identifies valley bottoms by classifying slope angle and
#' ranking elevation with respect to the surrounding topography across a range
#' of DEM resolutions. The MRVBF algorithm was developed using a 25 m DEM, so
#' if the input DEM has a different resolution then the slope threshold
#' `t_slope` needs to be adjusted from its default value of 16 in order to
#' maintain the relationship between slope and DEM resolution. This function
#' provides a convenient way to perform that calculation.
#'
#' @param res Numeric, the DEM resolution (pixel size, in the same units used
#'   to develop the original algorithm, e.g. metres).
#'
#' @return Numeric, the `t_slope` value to use for MRVBF with a DEM of
#'   resolution `res`.
#'
#' @references Gallant, J.C., Dowling, T.I. (2003). A multiresolution index of
#'   valley bottom flatness for mapping depositional areas. *Journal of
#'   Hydrology*, 272(1-4), 107-127.
#'
#' @export
#'
#' @examples
#' mrvbf_threshold(res = 10)
mrvbf_threshold <- function(res) {
  t_slope <- 116.57 * (res**-0.62)
  return(t_slope)
}


#' Split a raster grid into tiles for tile-based processing
#'
#' Splits a raster grid into tiles using the SAGA-GIS `grid_tools` / tiling
#' tool, wrapped for convenience. The tiles are saved as Rsagacmd temporary
#' files (unless `file_path` is given) and are loaded as a list of R objects
#' for further processing.
#'
#' @param x A `saga` object, as created by [saga_gis()].
#' @param grid A path to a GDAL-supported raster to apply tiling to, or a
#'   `SpatRaster`.
#' @param nx An integer with the number of x-pixels per tile.
#' @param ny An integer with the number of y-pixels per tile.
#' @param overlap An integer with the number of overlapping pixels between
#'   tiles. Default = 0.
#' @param file_path An optional file path to a directory used to store the
#'   raster tiles. If not supplied, a temporary directory is used and the
#'   tiles are registered as Rsagacmd temporary files (see
#'   [saga_show_tmpfiles()]).
#'
#' @return A list of `SpatRaster` objects (or `stars` objects if
#'   `raster_backend = "stars"` was used in [saga_gis()]) representing the
#'   tiled data.
#'
#' @seealso [saga_gis()] to create the `saga` object.
#'
#' @export
#' @examples
#' \dontrun{
#' # Initialize a saga object
#' saga <- saga_gis()
#'
#' # Generate a random DEM
#' dem <- saga$grid_calculus$random_terrain(radius = 15, iterations = 500)
#'
#' # Return tiled version of DEM
#' tiles <- tile_geoprocessor(x = saga, grid = dem, nx = 20, ny = 20)
#' }
tile_geoprocessor <- function(x, grid, nx, ny, overlap = 0, file_path = NULL) {
  if (is.null(file_path)) {
    include_as_tempfiles <- TRUE
    file_path <-
      file.path(tempdir(), paste0("tiles", floor(stats::runif(1, 0, 1e6))))
    
    if (!dir.exists(file_path)) {
      dir.create(file_path)
    }
  } else {
    include_as_tempfiles <- FALSE
  }
  
  x$grid_tools$tiling(
    grid = grid,
    overlap = overlap,
    nx = nx,
    ny = ny,
    tiles_path = file_path,
    tiles_save = TRUE,
    .all_outputs = FALSE,
    .intern = FALSE
  )
  
  tile_sdats <- list.files(file_path, pattern = "*.sdat$", full.names = TRUE)
  
  if (include_as_tempfiles) {
    pkg.env$sagaTmpFiles <- append(pkg.env$sagaTmpFiles, tile_sdats)
  }
  
  senv <- environment(x[[1]][[1]])$senv
  
  if (senv$raster_backend == "terra") {
    tiles <- sapply(tile_sdats, terra::rast)
  }
  
  if (senv$raster_backend == "stars") {
    tiles <- sapply(tile_sdats, stars::read_stars)
  }
  
  tiles
}


#' Apply crayon styling to text when crayon is available and color is supported
#'
#' crayon is in Suggests, so this falls back to the unstyled text when crayon
#' is not installed or when color output is not supported (e.g. during
#' `R CMD check`, where output is not a terminal), keeping messages clean on
#' CRAN.
#'
#' @param x character, the text to style.
#' @param ... character, crayon style names such as `"bold"` or `"red"`.
#'
#' @return character, the styled or plain text.
#'
#' @keywords internal
crayon_style <- function(x, ...) {
  styles <- c(...)

  if (length(styles) > 0 &&
      requireNamespace("crayon", quietly = TRUE) &&
      crayon::has_color()) {
    # apply styles one at a time (make_style takes a single style)
    for (s in styles) {
      x <- crayon::make_style(s)(x)
    }
    return(x)
  }

  x
}
