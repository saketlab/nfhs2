#' nfhs2: Query NFHS-2 microdata with DuckDB and Parquet
#'
#' @description
#' Gives a light, memory-safe interface to NFHS-2 (1998-99) unit-level
#' microdata. [nfhs2_harmonize()] gives rows that the `bharatverse` package
#' pools with the other NFHS rounds.
#'
#' **Usual workflow:**
#'
#' ```r
#' # 1. One time only: download and build the Parquet files and labels.duckdb
#' nfhs2_setup(dta_dir = "~/data/nfhs2_dta", output_dir = "~/data/nfhs2")
#'
#' # Or build from Stata DTA files you already downloaded:
#' nfhs2_build(dta_root = "~/data/NFHS2", output_dir = "~/data/nfhs2")
#'
#' # 2. In each session: connect
#' con <- nfhs2_connect("~/data/nfhs2")
#'
#' # 3. Search variables, inspect domains, and run survey-weighted estimates
#' nfhs2_find(con, "stunting")
#' nfhs2_domain_info()
#' nfhs2_questions("drinking water")
#'
#' # 4. Disconnect
#' nfhs2_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

# Column names for NSE contexts (dplyr::select, dplyr::rename, and more)
utils::globalVariables(c(
  "table_name", "variable", "variable_label", "topic",
  "populated", "v024_label", "pct", "n", "value"
))
