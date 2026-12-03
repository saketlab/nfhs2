# column names are cached per connection; views can be thousands wide
# a SQL query skips dbExistsTable(), which in duckdb >= 2.0 rejects I(name) and probes wide views
.nfhs2_tbl <- function(con, name) {
  dplyr::tbl(
    con,
    dbplyr::sql(paste0("SELECT * FROM ", DBI::dbQuoteIdentifier(con, name))),
    vars = .nfhs2_fields(con, name)
  )
}

.nfhs2_fields <- function(con, name) {
  cache <- attr(con, "nfhs2_fields")
  if (is.null(cache)) {
    return(DBI::dbListFields(con, name))
  }
  if (is.null(cache[[name]])) cache[[name]] <- DBI::dbListFields(con, name)
  cache[[name]]
}


.nfhs2_partition_tbls <- function(con) {
  .nfhs2_check_con(con)
  cached <- attr(con, "nfhs2_partition")
  if (!is.null(cached)) {
    return(cached)
  }
  all_tbls <- DBI::dbListTables(con)
  raw <- all_tbls[!grepl("^meta_|^labels\\.", all_tbls)]
  list(
    raw   = raw[!raw %in% NFHS2_VIEW_NAMES],
    views = intersect(all_tbls, NFHS2_VIEW_NAMES)
  )
}


#' Get a lazy tbl for a table or pre-joined view
#'
#' Accepts raw data tables (`"individual"`, `"children"`, ...) and pre-joined
#' views (`"mother_child"`, `"hh_member"`, ...). Refer to [nfhs2_tables()] and
#' [nfhs2_views()].
#'
#' @param con Connection from [nfhs2_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs2.data_dir"))
#' con <- nfhs2_connect()
#' ind <- nfhs2_table(con, "individual")
#'
#' # Pre-joined view
#' nfhs2_table(con, "mother_child") |>
#'   dplyr::select(caseid, v024, v457, hw70) |>
#'   head(5) |>
#'   dplyr::collect()
#' nfhs2_disconnect(con)
nfhs2_table <- function(con, table) {
  table <- .check_table_arg(table, allow_null = FALSE)
  tbls <- .nfhs2_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  .nfhs2_tbl(con, table)
}


#' List raw data tables
#'
#' One table for each Parquet file. For pre-joined views, refer to [nfhs2_views()].
#'
#' @param con Connection from [nfhs2_connect()].
#' @return Character vector of table names.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs2.data_dir"))
#' con <- nfhs2_connect()
#' nfhs2_tables(con)
#' nfhs2_disconnect(con)
nfhs2_tables <- function(con) .nfhs2_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views that [nfhs2_connect()] registers. Each view joins two NFHS-2
#' tables on their ID columns. The views do not copy data. If a source table
#' of a view was missing at connection time, the result does not include that
#' view.
#'
#' @param con Connection from [nfhs2_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examplesIf !is.null(getOption("nfhs2.data_dir"))
#' con <- nfhs2_connect()
#' nfhs2_views(con)
#' nfhs2_disconnect(con)
nfhs2_views <- function(con) .nfhs2_partition_tbls(con)$views
