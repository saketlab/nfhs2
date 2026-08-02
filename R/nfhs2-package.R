#' nfhs2: Query NFHS-2 microdata via DuckDB and Parquet
#'
#' @description
#' Provides a lightweight interface to NFHS-2 unit-level microdata.
#'
#' **Typical workflow:**
#'
#' ```r
#' # 1. One-time: convert DTA files to Parquet + labels.duckdb
#' nfhs2_build(
#'   dta_root   = "/path/to/NFHS2",   # contains Births/, Individual/, etc.
#'   output_dir = "~/data/nfhs2"
#' )
#'
#' # 2. Every session: connect
#' con <- nfhs2_connect("~/data/nfhs2")
#'
#' # 3. Query lazily with dplyr
#' library(dplyr)
#' nfhs2_table(con, "individual") |>
#'   filter(v025 == 1) |>           # urban
#'   select(caseid, v024, v106, v133) |>
#'   collect()
#'
#' # 4. Look up variable meanings
#' nfhs2_search_vars(con, "education")
#' nfhs2_var_label(con, "v106")
#' nfhs2_val_labels(con, "v106", as_vector = TRUE)
#'
#' # 5. Decode coded columns after collect()
#' df |> nfhs2_decode(con, v106, table = "individual")
#'
#' # 6. Disconnect
#' nfhs2_disconnect(con)
#' ```
#'
#' @importFrom rlang .data := %||%
#' @importFrom ggplot2 %+replace%
#' @importFrom dbplyr sql
#' @keywords internal
"_PACKAGE"

utils::globalVariables(c(
  "state_join", "table_name", "variable", "variable_label", "topic", "populated",
  "caseid", "v024", "ssdist", "v025", "bord", "sex", "b4",
  "parity", "sequence", "n", "similarity", "value", "label"
))
