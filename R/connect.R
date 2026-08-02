#' Connect to the NFHS-2 data directory
#'
#' Opens a DuckDB in-memory connection and registers each Parquet file as a
#' view, then attaches `labels.duckdb` as a read-only schema named `labels`.
#'
#' ## Memory
#'
#' The defaults keep the query engine inside a ~1GB budget: DuckDB is capped by
#' `memory_limit`, spills to `temp_directory` rather than aborting, and runs a
#' bounded number of `threads`. Filters, joins, `nfhs2_domain()` and every
#' grouped summary therefore run in a few hundred MB regardless of table size.
#'
#' What these settings cannot bound is the size of a result you pull into R.
#' `collect()` materialises the result in R's heap, and the NFHS-2 recodes are
#' extremely wide -- `births` is 268,879 rows x 967 columns and `individual` is
#' 90,303 x 2,272. Collecting either in full needs several GB no matter how
#' DuckDB is configured. Aggregate first, or `select()` the columns you need:
#'
#' ```r
#' # ~6GB in R: 260 million cells
#' nfhs2_table(con, "births") |> collect()
#'
#' # a few hundred MB: DuckDB aggregates, R receives one row per group
#' nfhs2_table(con, "births") |> nfhs2_by_state() |>
#'   dplyr::summarise(n = dplyr::n()) |> collect()
#' ```
#'
#' @param data_dir Directory containing `*.parquet` files and `labels.duckdb`.
#'   Can be set globally via `options(nfhs2.data_dir = "...")`.
#' @param read_only Logical. Default `TRUE`. Passed to `DBI::dbConnect()`.
#' @param memory_limit DuckDB memory cap. Defaults to `"1GB"`, which keeps
#'   whole-table scans and joins comfortably under 2GB of resident memory;
#'   anything larger spills to `temp_directory` instead of growing the heap.
#' @param temp_directory DuckDB spill directory. Without a writable one
#'   DuckDB aborts instead of spilling.
#' @param threads DuckDB thread count. Each thread holds its own row-group
#'   buffer and the NFHS-2 recodes are very wide (~1000 columns), so the default
#'   of `4` bounds peak memory on many-core machines where DuckDB would
#'   otherwise start one thread per core. `NULL` leaves DuckDB's default.
#'
#' @return A `DBIConnection` object. Pass to all other `nfhs2_*` functions.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#' nfhs2_table(con, "individual")
#' nfhs2_disconnect(con)
#' }
nfhs2_connect <- function(data_dir = getOption("nfhs2.data_dir"), read_only = TRUE,
                          memory_limit = "1GB",
                          temp_directory = file.path(tempdir(), "nfhs2-duckdb"),
                          threads = 4L) {
  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(nfhs2.data_dir = '/path/to/nfhs2')}"
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  parquet_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(parquet_files) == 0) {
    cli::cli_abort("No .parquet files found in {data_dir}. Run {.fn nfhs2_build} first.")
  }

  memory_limit <- .check_memory_limit(memory_limit)
  threads <- .check_count(threads, "threads", allow_null = TRUE)

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:", read_only = read_only)
  .duckdb_tune(con, memory_limit, temp_directory, threads)

  tbl_names <- character(length(parquet_files))
  for (i in seq_along(parquet_files)) {
    tbl_names[[i]] <- tools::file_path_sans_ext(basename(parquet_files[[i]]))
    DBI::dbExecute(con, sprintf(
      "CREATE VIEW %s AS SELECT * FROM read_parquet('%s')",
      DBI::dbQuoteIdentifier(con, tbl_names[[i]]), .sql_str(parquet_files[[i]])
    ))
  }

  labels_db <- file.path(data_dir, "labels.duckdb")
  tryCatch(
    DBI::dbExecute(con, sprintf("ATTACH '%s' AS labels (READ_ONLY)", .sql_str(labels_db))),
    error = function(e) {
      cli::cli_warn(
        "Could not attach labels.duckdb. Label functions will not work. {conditionMessage(e)}"
      )
    }
  )

  .register_views(con)
  .register_cmc_macros(con)

  attr(con, "nfhs2_data_dir") <- data_dir
  attr(con, "nfhs2_partition") <- .nfhs2_partition_tbls(con)
  cli::cli_alert_success(
    "Connected. {length(parquet_files)} table(s): {paste(tbl_names, collapse = ', ')}"
  )
  con
}


.register_cmc_macros <- function(con) {
  DBI::dbExecute(con,
    "CREATE OR REPLACE MACRO cmc_year(cmc) AS
     1900 + CAST(FLOOR((cmc - 1) / 12) AS INTEGER)")
  DBI::dbExecute(con,
    "CREATE OR REPLACE MACRO cmc_month(cmc) AS
     CAST(((CAST(cmc AS INTEGER) - 1) % 12) + 1 AS INTEGER)")
  DBI::dbExecute(con,
    "CREATE OR REPLACE MACRO cmc_date(cmc) AS
     MAKE_DATE(cmc_year(cmc), cmc_month(cmc), 1)")
}


#' Disconnect from NFHS-2
#'
#' @param con Connection returned by [nfhs2_connect()].
#' @return Invisibly `NULL`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#' nfhs2_disconnect(con)
#' }
nfhs2_disconnect <- function(con) {
  DBI::dbDisconnect(con, shutdown = TRUE)
  invisible(NULL)
}
