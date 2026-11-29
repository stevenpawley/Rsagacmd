test_that("TIN parameters are parsed with feature 'TIN' and correct io", {
  testthat::skip_on_cran()

  p_out <- Rsagacmd:::parameter(
    type = "TIN, output",
    name = "TIN",
    alias = "tin",
    identifier = "TIN",
    description = "",
    constraints = ""
  )
  testthat::expect_equal(p_out$feature, "TIN")
  testthat::expect_equal(p_out$io, "Output")

  p_in <- Rsagacmd:::parameter(
    type = "TIN, input",
    name = "TIN",
    alias = "tin",
    identifier = "TIN",
    description = "",
    constraints = ""
  )
  testthat::expect_equal(p_in$feature, "TIN")
  testthat::expect_equal(p_in$io, "Input")
})

test_that("TIN outputs use the vector format for tempfiles and format checks", {
  testthat::skip_on_cran()

  p <- Rsagacmd:::parameter(
    type = "TIN, output",
    name = "TIN",
    alias = "tin",
    identifier = "TIN",
    description = "",
    constraints = ""
  )

  # automatic tempfile for a TIN output uses the vector format extension,
  # because SAGA stores TINs as 3D vector files
  out <- Rsagacmd:::update_parameters_tempfiles(
    list(tin = p), tempdir(), ".sgrd", ".gpkg"
  )
  testthat::expect_match(out$tin$files, "\\.gpkg$")

  # format check compares against vector_format, like shapes
  testthat::expect_null(
    Rsagacmd:::check_output_format(
      list(feature = "TIN", files = "a.gpkg"), ".sgrd", ".gpkg"
    )
  )
  testthat::expect_error(
    Rsagacmd:::check_output_format(
      list(feature = "TIN", files = "a.shp"), ".sgrd", ".gpkg"
    ),
    regexp = "vector_format"
  )
})

test_that("parameters with NA feature do not crash tempfile/format handling", {
  testthat::skip_on_cran()

  # an unrecognized SAGA type that is still an output leaves feature = NA
  p <- Rsagacmd:::parameter(
    type = "Mystery, output",
    name = "X",
    alias = "x",
    identifier = "X",
    description = "",
    constraints = ""
  )
  testthat::expect_true(is.na(p$feature))
  testthat::expect_equal(p$io, "Output")

  # tempfile allocation must fail with the clear message, not with
  # "missing value where TRUE/FALSE needed"
  testthat::expect_error(
    Rsagacmd:::update_parameters_tempfiles(
      list(x = p), tempdir(), ".sgrd", ".gpkg"
    ),
    regexp = "cannot determine"
  )

  # the format check must skip NA features silently
  testthat::expect_null(
    Rsagacmd:::check_output_format(
      list(feature = NA_character_, files = "a.xyz"), ".sgrd", ".gpkg"
    )
  )
})

test_that("tin_tools is available and Grid to TIN returns an sf object", {
  testthat::skip_on_cran()
  testthat::skip_if(is.null(tryCatch(search_saga(), error = function(e) NULL)))

  saga <- saga_gis()
  testthat::expect_true("tin_tools" %in% names(saga))

  dem <- read_srtm()

  # automatic tempfile output is read back as sf
  tin <- saga$tin_tools$grid_to_tin(grid = dem)
  testthat::expect_s3_class(tin, "sf")
  testthat::expect_gt(nrow(tin), 0)

  # explicit output path is honored and read back
  f <- tempfile(fileext = ".gpkg")
  saga2 <- saga_gis(all_outputs = FALSE)
  tin2 <- saga2$tin_tools$grid_to_tin(grid = dem, tin = f)
  testthat::expect_true(file.exists(f))
  testthat::expect_s3_class(tin2, "sf")
  testthat::expect_gt(nrow(tin2), 0)
})
