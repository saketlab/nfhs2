.nfhs2_partition_tbls <- function(con) {
  cached <- attr(con, "nfhs2_partition")
  if (!is.null(cached)) return(cached)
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
#' views (`"mother_child"`, `"hh_member"`, ...). See [nfhs2_tables()] and
#' [nfhs2_views()].
#'
#' @param con Connection from [nfhs2_connect()].
#' @param table Table or view name.
#'
#' @return Lazy `tbl_dbi`.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#'
#' # Raw table
#' ind <- nfhs2_table(con, "individual")
#'
#' # Pre-joined view
#' mc <- nfhs2_table(con, "mother_child")
#' mc |>
#'   dplyr::select(caseid, v024, v025, hw5) |>
#'   dplyr::collect()
#' }
nfhs2_table <- function(con, table) {
  tbls <- .nfhs2_partition_tbls(con)
  if (!table %in% c(tbls$raw, tbls$views)) {
    cli::cli_abort(c(
      "x" = "Table/view {.val {table}} not found.",
      "i" = "Data tables: {.val {tbls$raw}}",
      "i" = "Pre-joined views: {.val {tbls$views}}"
    ))
  }
  dplyr::tbl(con, table)
}


#' List raw data tables
#'
#' One table per Parquet file. For pre-joined views see [nfhs2_views()].
#'
#' @param con Connection from [nfhs2_connect()].
#' @return Character vector of table names.
#' @export
nfhs2_tables <- function(con) .nfhs2_partition_tbls(con)$raw


#' List pre-joined views
#'
#' SQL views registered at connect time. Each joins two NFHS-2 tables on
#' `caseid`; no data is copied. Returns `character(0)` if a source table was
#' missing at connect.
#'
#' @param con Connection from [nfhs2_connect()].
#' @return Character vector of view names.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#' nfhs2_views(con)
#' # [1] "mother_child"  "mother_birth"  "hh_individual" "hh_member"
#' }
nfhs2_views <- function(con) .nfhs2_partition_tbls(con)$views
