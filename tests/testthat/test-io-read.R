test_that("read_output loads Shapes list and Table list outputs", {
  testthat::skip_on_cran()

  # regression: "Shapes list" and "Table list" outputs were previously
  # missing from the switch in read_output and were silently dropped (NULL)
  nc <- sf::st_read(system.file("shape/nc.shp", package = "sf"), quiet = TRUE)
  f1 <- tempfile(fileext = ".gpkg")
  f2 <- tempfile(fileext = ".gpkg")
  sf::st_write(nc, f1, quiet = TRUE)
  sf::st_write(nc, f2, quiet = TRUE)

  param <- list(
    files = paste(f1, f2, sep = ";"),
    alias = "out",
    feature = "Shapes list"
  )
  res <- Rsagacmd:::read_output(
    param,
    raster_backend = "terra",
    vector_backend = "sf",
    .intern = TRUE,
    .all_outputs = FALSE
  )
  testthat::expect_length(res, 2)
  testthat::expect_named(res, c("out_1", "out_2"))
  testthat::expect_s3_class(res[[1]], "sf")
  testthat::expect_s3_class(res[[2]], "sf")

  # a single file in a list output is unlisted, as for grid lists
  param1 <- list(files = f1, alias = "out", feature = "Shapes list")
  res1 <- Rsagacmd:::read_output(
    param1,
    raster_backend = "terra",
    vector_backend = "sf",
    .intern = TRUE,
    .all_outputs = FALSE
  )
  testthat::expect_s3_class(res1, "sf")

  # table list outputs
  t1 <- tempfile(fileext = ".csv")
  t2 <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(a = 1:3), t1, row.names = FALSE)
  utils::write.csv(data.frame(a = 4:6), t2, row.names = FALSE)

  paramt <- list(
    files = paste(t1, t2, sep = ";"),
    alias = "out",
    feature = "Table list"
  )
  rest <- Rsagacmd:::read_output(
    paramt,
    raster_backend = "terra",
    vector_backend = "sf",
    .intern = TRUE,
    .all_outputs = FALSE
  )
  testthat::expect_length(rest, 2)
  testthat::expect_named(rest, c("out_1", "out_2"))
  testthat::expect_s3_class(rest[[1]], "tbl_df")
})

test_that("check_output_format reports vector_format for Shapes list outputs", {
  testthat::skip_on_cran()

  param <- list(feature = "Shapes list", files = "a.gpkg;b.shp")

  # the error must name vector_format (not raster_format) and the offending
  # vector extension
  testthat::expect_error(
    Rsagacmd:::check_output_format(param, ".sgrd", ".gpkg"),
    regexp = "vector_format.*shp"
  )
})
