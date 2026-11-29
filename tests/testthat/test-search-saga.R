test_that("newest_saga_cmd picks the newest installation and returns one path", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  # fake saga_cmd executables that report a version via --version
  make_fake <- function(version) {
    f <- tempfile()
    writeLines(
      c("#!/bin/sh", paste0("echo 'SAGA Version: ", version, "'")),
      f
    )
    Sys.chmod(f, "0755")
    f
  }

  old <- make_fake("8.0.0")
  new <- make_fake("9.9.3")
  tie <- make_fake("9.9.3")

  # the newest version is selected
  testthat::expect_equal(Rsagacmd:::newest_saga_cmd(c(old, new)), new)

  # on a version tie the first of the newest is returned, and the result is
  # always a single path (previously a tie returned multiple paths, which
  # broke saga_gis() with a "condition has length > 1" error)
  res <- Rsagacmd:::newest_saga_cmd(c(old, new, tie))
  testthat::expect_length(res, 1)
  testthat::expect_equal(res, new)

  # an installation whose version cannot be determined is treated as oldest
  # (previously max()/comparison on a list of numeric_version threw an error)
  broken <- tempfile()
  writeLines(c("#!/bin/sh", "exit 1"), broken)
  Sys.chmod(broken, "0755")
  testthat::expect_equal(Rsagacmd:::newest_saga_cmd(c(broken, old)), old)
})
