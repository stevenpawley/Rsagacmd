test_that("saga_version parses versions with multi-digit components", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  make_fake <- function(output) {
    f <- tempfile()
    writeLines(c("#!/bin/sh", paste0("echo '", output, "'")), f)
    Sys.chmod(f, "0755")
    f
  }

  # regression: a two-digit major version was previously parsed as "0.0.1",
  # which would break all version checks in saga_gis() for SAGA-GIS >= 10
  testthat::expect_equal(
    Rsagacmd:::saga_version(make_fake("SAGA Version: 10.0.1")),
    as.numeric_version("10.0.1")
  )

  testthat::expect_equal(
    Rsagacmd:::saga_version(make_fake("SAGA Version: 9.9.3")),
    as.numeric_version("9.9.3")
  )

  testthat::expect_equal(
    Rsagacmd:::saga_version(make_fake("SAGA Version: 2.3.1")),
    as.numeric_version("2.3.1")
  )
})

test_that("saga_version errors clearly when the version cannot be determined", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  broken <- tempfile()
  writeLines(c("#!/bin/sh", "exit 1"), broken)
  Sys.chmod(broken, "0755")

  testthat::expect_error(
    Rsagacmd:::saga_version(broken),
    regexp = "Could not determine the SAGA-GIS version"
  )
})
