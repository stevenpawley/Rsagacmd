test_that("saga_execute aborts on any non-zero saga_cmd exit status", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  # fake saga_cmd executable that exits with status 2; previously only
  # status == 1 was treated as a failure and other statuses fell through
  # to reading outputs that were never created
  fake_bin <- tempfile()
  writeLines(c("#!/bin/sh", "exit 2"), fake_bin)
  Sys.chmod(fake_bin, "0755")

  out_file <- tempfile(fileext = ".sgrd")

  params <- list(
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

  testthat::expect_error(
    saga_execute(lib = "lib", tool = "tool", senv = senv),
    regexp = "exit status 2"
  )
})

test_that("saga_execute aborts when saga_cmd is killed by a signal", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  # fake saga_cmd that kills itself; processx reports this as a non-zero or
  # NA exit status, which must also be treated as a failure
  fake_bin <- tempfile()
  writeLines(c("#!/bin/sh", "kill -9 $$"), fake_bin)
  Sys.chmod(fake_bin, "0755")

  out_file <- tempfile(fileext = ".sgrd")

  params <- list(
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

  testthat::expect_error(
    saga_execute(lib = "lib", tool = "tool", senv = senv),
    regexp = "exit status"
  )
})

test_that("saga_cmd stderr error blocks are split onto separate lines", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  # fake saga_cmd that fails with two concatenated [Error] blocks, as real
  # saga_cmd does (no newline between them)
  fake_bin <- tempfile()
  writeLines(
    c("#!/bin/sh", 'printf "[Error] first[Error] second" >&2', "exit 1"),
    fake_bin
  )
  Sys.chmod(fake_bin, "0755")

  out_file <- tempfile(fileext = ".sgrd")

  params <- list(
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

  err <- tryCatch(
    saga_execute(lib = "lib", tool = "tool", senv = senv),
    error = function(e) conditionMessage(e)
  )
  testthat::expect_match(err, "exit status")
  testthat::expect_match(err, "first\n\\[Error\\] second")
})

test_that("saga_execute warns on unrecognized arguments but not dot-arguments", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")

  # fake saga_cmd that exits successfully
  fake_bin <- tempfile()
  writeLines(c("#!/bin/sh", "exit 0"), fake_bin)
  Sys.chmod(fake_bin, "0755")

  out_file <- tempfile(fileext = ".sgrd")

  params <- list(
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

  collect_warnings <- function(expr) {
    w <- character()
    withCallingHandlers(
      expr,
      warning = function(warn) {
        w <<- c(w, conditionMessage(warn))
        invokeRestart("muffleWarning")
      }
    )
    w
  }

  # a typo'd argument name (e.g. 'demm') produces a warning ...
  w <- collect_warnings(
    saga_execute("lib", "tool", senv, NULL, NULL, NULL, list(demm = 1))
  )
  testthat::expect_length(w, 1)
  testthat::expect_match(w, "demm")

  # ... while internal dot-prefixed arguments (e.g. '.verbose', which the
  # generated tool functions pass through in the args list) do not warn
  w <- collect_warnings(
    saga_execute("lib", "tool", senv, NULL, NULL, NULL, list(.verbose = TRUE))
  )
  testthat::expect_length(w, 0)
})
