test_that("validate_parameter enforces numeric range and integer constraints", {
  testthat::skip_on_cran()

  p <- Rsagacmd:::parameter(
    type = "Integer",
    name = "Radius",
    alias = "radius",
    identifier = "RADIUS",
    description = "",
    constraints = "Minimum: 0; Maximum: 10; Default: 5"
  )

  testthat::expect_null(Rsagacmd:::validate_parameter(p, "radius", 5))
  testthat::expect_error(
    Rsagacmd:::validate_parameter(p, "radius", 99),
    regexp = "<="
  )
  testthat::expect_error(
    Rsagacmd:::validate_parameter(p, "radius", -1),
    regexp = ">="
  )
  testthat::expect_error(
    Rsagacmd:::validate_parameter(p, "radius", 2.5),
    regexp = "whole number"
  )

  # constraints that could not be parsed are not enforced
  p2 <- Rsagacmd:::parameter(
    type = "Integer",
    name = "X",
    alias = "x",
    identifier = "X",
    description = "",
    constraints = ""
  )
  testthat::expect_null(Rsagacmd:::validate_parameter(p2, "x", -1e9))
})

test_that("validate_parameter enforces choice constraints", {
  testthat::skip_on_cran()

  pc <- Rsagacmd:::parameter(
    type = "Choice",
    name = "Format",
    alias = "format",
    identifier = "FORMAT",
    description = "",
    constraints = paste(
      "Available Choices:",
      "[0] ESRI Shapefile",
      "[1] GeoPackage",
      "Default: 0",
      sep = "\n"
    )
  )

  # both the index and the label are accepted
  testthat::expect_null(Rsagacmd:::validate_parameter(pc, "format", 1))
  testthat::expect_null(Rsagacmd:::validate_parameter(pc, "format", "GeoPackage"))
  testthat::expect_error(
    Rsagacmd:::validate_parameter(pc, "format", 7),
    regexp = "must be one of"
  )
})

test_that("validate_parameter enforces boolean constraints", {
  testthat::skip_on_cran()

  pb <- Rsagacmd:::parameter(
    type = "Boolean",
    name = "Flag",
    alias = "flag",
    identifier = "FLAG",
    description = "",
    constraints = ""
  )

  testthat::expect_null(Rsagacmd:::validate_parameter(pb, "flag", TRUE))
  testthat::expect_null(Rsagacmd:::validate_parameter(pb, "flag", 0))
  testthat::expect_error(
    Rsagacmd:::validate_parameter(pb, "flag", "yes"),
    regexp = "logical"
  )
})

test_that("saga_execute validates arguments before running saga_cmd", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  fake_bin <- tempfile()
  writeLines(c("#!/bin/sh", "exit 0"), fake_bin)
  Sys.chmod(fake_bin, "0755")

  out_file <- tempfile(fileext = ".sgrd")

  params <- list(
    radius = Rsagacmd:::parameter(
      type = "Integer",
      name = "Radius",
      alias = "radius",
      identifier = "RADIUS",
      description = "",
      constraints = "Minimum: 0; Maximum: 10; Default: 5"
    ),
    out = Rsagacmd:::parameter(
      type = "Output Grid",
      name = "Output",
      alias = "out",
      identifier = "OUT",
      description = "",
      constraints = ""
    )
  )
  params$out$value <- out_file
  params$out$files <- out_file

  senv <- list(
    libraries = list(lib = list(tool = list(params = params, tool_id = "0"))),
    saga_cmd = fake_bin,
    saga_config = NULL,
    temp_path = tempdir(),
    raster_backend = "terra",
    vector_backend = "sf",
    verbose = FALSE,
    intern = TRUE,
    all_outputs = TRUE,
    raster_format = ".sgrd",
    vector_format = ".gpkg"
  )

  # out-of-range value aborts before saga_cmd is executed
  testthat::expect_error(
    saga_execute("lib", "tool", senv, NULL, NULL, NULL, list(radius = 99)),
    regexp = "<="
  )

  # a valid value passes validation (the fake binary exits 0; the missing
  # output file is handled by read_output's tryCatch)
  res <- saga_execute("lib", "tool", senv, NULL, NULL, NULL, list(radius = 5))
  testthat::expect_type(res, "list")
})

test_that("validate_parameter skips parameters with unrecognized type", {
  testthat::skip_on_cran()

  # SAGA's "value range" type (e.g. the TPI tools' radius params) matches no
  # feature pattern, leaving feature = NA; validation must skip it silently
  # instead of erroring with "missing value where TRUE/FALSE needed"
  p <- Rsagacmd:::parameter(
    type = "Value range",
    name = "Radius",
    alias = "radius",
    identifier = "RADIUS",
    description = "",
    constraints = "Minimum: 0; Maximum: 10; Default: 5"
  )
  testthat::expect_true(is.na(p$feature))
  testthat::expect_null(Rsagacmd:::validate_parameter(p, "radius", 99))
})

test_that("crayon_style falls back to plain text when color is unsupported", {
  testthat::skip_on_cran()

  res <- Rsagacmd:::crayon_style("hello", "red", "bold")

  if (requireNamespace("crayon", quietly = TRUE) && crayon::has_color()) {
    testthat::expect_true(res != "hello")
  } else {
    testthat::expect_equal(res, "hello")
  }

  # no styles requested always returns plain text
  testthat::expect_equal(Rsagacmd:::crayon_style("hello"), "hello")
})

test_that("crayon_style applies multiple styles when color is enabled", {
  testthat::skip_on_cran()
  testthat::skip_if_not_installed("crayon")

  # testthat forces colors off for reproducible output via cli.num_colors,
  # which crayon::has_color() consults first -- re-enable it here
  old <- options(cli.num_colors = 256)
  on.exit(options(old), add = TRUE)

  # multiple styles must not error (make_style takes a single style) and the
  # text must be preserved inside the ANSI codes
  res <- Rsagacmd:::crayon_style("hello", "red", "bold")
  testthat::expect_true(res != "hello")
  testthat::expect_match(res, "hello")
})
