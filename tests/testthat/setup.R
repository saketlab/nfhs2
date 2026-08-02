library(DBI)
library(duckdb)

# One parquet file, no labels.duckdb: enough for connect()'s view registration
# and memory settings without the real ~100MB of microdata.
fixture_data_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbExecute(con, sprintf(
    "COPY (SELECT 1 AS v001, 2 AS v024) TO '%s' (FORMAT PARQUET)",
    file.path(dir, "individual.parquet")
  ))
  dir
}
