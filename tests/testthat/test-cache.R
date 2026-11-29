test_that("saga_gis caches parsed libraries and reuses them", {
  testthat::skip_on_cran()
  testthat::skip_if(is.null(tryCatch(search_saga(), error = function(e) NULL)))

  cache_dir <- tempfile()
  old <- Sys.getenv("RSAGACMD_CACHE_DIR")
  Sys.setenv(RSAGACMD_CACHE_DIR = cache_dir)
  on.exit(Sys.setenv(RSAGACMD_CACHE_DIR = old), add = TRUE)

  saga_clear_cache()
  testthat::expect_length(list.files(cache_dir, pattern = "[.]rds$"), 0)

  # first call parses the docs and writes exactly one cache file
  s1 <- saga_gis()
  cache_files <- list.files(cache_dir, pattern = "[.]rds$", full.names = TRUE)
  testthat::expect_length(cache_files, 1)
  mtime <- file.mtime(cache_files)

  # second call reads the cache: identical libraries, cache file untouched
  s2 <- saga_gis()
  testthat::expect_equal(names(s1), names(s2))
  testthat::expect_equal(names(s1$grid_calculus), names(s2$grid_calculus))
  testthat::expect_equal(file.mtime(cache_files), mtime)

  # opt_lib produces a separate cache entry
  s1b <- saga_gis(opt_lib = "grid_calculus")
  testthat::expect_length(
    list.files(cache_dir, pattern = "[.]rds$"),
    2
  )

  # refresh = TRUE still returns the same libraries
  s3 <- saga_gis(refresh = TRUE)
  testthat::expect_equal(names(s3), names(s1))

  # use_cache = FALSE never writes to the cache
  saga_clear_cache()
  saga_gis(use_cache = FALSE)
  testthat::expect_length(list.files(cache_dir, pattern = "[.]rds$"), 0)

  # saga_clear_cache empties the cache directory
  saga_gis()
  testthat::expect_length(list.files(cache_dir, pattern = "[.]rds$"), 1)
  saga_clear_cache()
  testthat::expect_length(list.files(cache_dir, pattern = "[.]rds$"), 0)
})

test_that("a corrupt cache file falls back to live parsing", {
  testthat::skip_on_cran()
  testthat::skip_if(is.null(tryCatch(search_saga(), error = function(e) NULL)))

  cache_dir <- tempfile()
  old <- Sys.getenv("RSAGACMD_CACHE_DIR")
  Sys.setenv(RSAGACMD_CACHE_DIR = cache_dir)
  on.exit(Sys.setenv(RSAGACMD_CACHE_DIR = old), add = TRUE)

  s1 <- saga_gis()
  f <- list.files(cache_dir, pattern = "[.]rds$", full.names = TRUE)
  testthat::expect_length(f, 1)

  # corrupt the cache entry; saga_gis must ignore it and rewrite a valid one
  writeLines("not an rds file", f)
  s2 <- saga_gis()
  testthat::expect_equal(names(s1), names(s2))
  testthat::expect_type(readRDS(f), "list")
})

test_that("an unusable cache directory disables caching without error", {
  testthat::skip_on_cran()
  testthat::skip_on_os("windows")
  testthat::skip_if(is.null(tryCatch(search_saga(), error = function(e) NULL)))

  # /proc cannot be written to, so no cache directory can be created there
  old <- Sys.getenv("RSAGACMD_CACHE_DIR")
  Sys.setenv(RSAGACMD_CACHE_DIR = file.path("/proc", "rsagacmd-no-create"))
  on.exit(Sys.setenv(RSAGACMD_CACHE_DIR = old), add = TRUE)

  testthat::expect_null(Rsagacmd:::saga_cache_dir())
  s <- saga_gis()
  testthat::expect_gt(length(s), 0)
})

test_that("default cache location is the per-user cache dir", {
  testthat::skip_on_cran()
  testthat::skip_if(Sys.getenv("RSAGACMD_CACHE_DIR") != "")

  # R CMD check redirects R_user_dir to a temporary directory, so using it
  # leaves no files on CRAN servers
  if (getRversion() >= "4.0.0") {
    testthat::expect_equal(
      Rsagacmd:::saga_cache_dir(),
      tools::R_user_dir("Rsagacmd", "cache")
    )
  }
})
