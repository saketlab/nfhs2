test_that("nfhs2_build validates its memory-safety arguments", {
  skip_if_not_installed("haven")
  skip_if_not_installed("arrow")
  out <- withr::local_tempdir()

  expect_error(nfhs2_build("x", out, chunk_size = 0), "chunk_size")
  expect_error(nfhs2_build("x", out, chunk_size = NA), "chunk_size")
  expect_error(nfhs2_build("x", out, threads = 0), "threads")
  expect_error(nfhs2_build("x", out, chunk_bytes = 1), "chunk_bytes")
  expect_error(nfhs2_build("x", out, memory_limit = "plenty"), "memory_limit")
  expect_error(nfhs2_build("x", out, tables = "couples"), "Unknown table")
})

test_that(".rows_per_chunk trades rows against columns to hold a cell budget", {
  expect_equal(.rows_per_chunk(2272L, 50000L, 100e6), 5501L) # widest table
  expect_equal(.rows_per_chunk(181L, 50000L, 100e6), 50000L)
  expect_equal(.rows_per_chunk(1e6, 50000L, 100e6), 1000L)

  for (n_cols in c(3L, 181L, 967L, 2272L)) {
    expect_lte(.rows_per_chunk(n_cols, 50000L, 100e6) * n_cols * 8, 100e6)
  }
})

test_that(".parse_bytes reads DuckDB size strings", {
  expect_equal(.parse_bytes("512MB"), 512e6)
  expect_equal(.parse_bytes("1GB"), 1e9)
  expect_equal(.parse_bytes("2.5GB"), 2.5e9)
})
