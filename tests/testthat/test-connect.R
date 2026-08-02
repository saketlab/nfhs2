test_that("nfhs2_connect errors with helpful message when data_dir is NULL", {
  withr::with_options(list(nfhs2.data_dir = NULL), {
    expect_error(nfhs2_connect(), "data_dir.*NULL")
  })
})

test_that("nfhs2_connect errors when no parquet files exist", {
  tmp <- withr::local_tempdir()
  expect_error(nfhs2_connect(tmp), "No .parquet files")
})

test_that("nfhs2_connect rejects malformed memory settings", {
  dir <- fixture_data_dir()
  expect_error(nfhs2_connect(dir, memory_limit = "lots"), "memory_limit")
  expect_error(nfhs2_connect(dir, threads = 0), "threads")
})

test_that("nfhs2_connect applies memory_limit and spills to temp_directory", {
  dir <- fixture_data_dir()
  spill <- withr::local_tempdir()

  con <- suppressWarnings(nfhs2_connect(dir, memory_limit = "512MB", temp_directory = spill))
  withr::defer(nfhs2_disconnect(con))

  settings <- DBI::dbGetQuery(
    con,
    "SELECT name, value FROM duckdb_settings()
     WHERE name IN ('memory_limit', 'temp_directory', 'threads')"
  )
  vals <- stats::setNames(settings$value, settings$name)

  # DuckDB reports the limit in its own units ("512MB" -> "488.2 MiB").
  expect_equal(as.numeric(sub(" .*", "", vals[["memory_limit"]])), 512e6 / 2^20,
               tolerance = 0.01)
  expect_equal(normalizePath(vals[["temp_directory"]]), normalizePath(spill))
  expect_equal(as.integer(vals[["threads"]]), 4L)
  expect_true("individual" %in% nfhs2_tables(con))
})
