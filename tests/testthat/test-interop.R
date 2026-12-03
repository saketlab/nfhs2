test_that("nfhs2_harmonize returns the shared cross-round columns for every domain", {
  con <- .nfhs2_test_fixture()
  shared <- c("round", "round_num", "survey_year", "state", "region", "residence", "weight", "psu", "strata")
  for (dom in c("nutrition", "education", "reproductive_health", "marriage", "births", "household", "wealth")) {
    h <- nfhs2_harmonize(con, dom)
    expect_s3_class(h, "tbl_df")
    expect_gt(nrow(h), 0L)
    expect_identical(names(h)[seq_along(shared)], shared)
    expect_equal(unique(h$round), "NFHS-2")
    expect_equal(unique(h$round_num), 2L)
    expect_type(h$psu, "integer")
    expect_type(h$strata, "integer")
  }
  ha <- nfhs2_harmonize(con, "anemia")
  expect_equal(nrow(ha), 20L)
  expect_true("anemic" %in% names(ha))
  expect_true(all(ha$state %in% c(NA, nfhs2_state_label(unique(nfhs2_table(con, "individual") |> dplyr::pull(v024))))))
})

test_that("nfhs2_svydesign takes pooled data with weights already scaled", {
  skip_if_not_installed("survey")
  con <- .nfhs2_test_fixture()
  h <- nfhs2_harmonize(con, "education")
  h$psu_pooled <- 2e7 + h$psu
  h$strata_pooled <- 2e7 + h$strata
  pooled <- structure(h, class = c("nfhs_pooled", class(h)))
  des <- suppressMessages(nfhs2_svydesign(pooled))
  expect_equal(sum(stats::weights(des)), sum(h$weight))
  des_w <- suppressMessages(nfhs2_svydesign(pooled, weight = "weight"))
  expect_equal(sum(stats::weights(des_w)), sum(h$weight))
  est <- withr::with_options(list(survey.lonely.psu = "adjust"), nfhs2_svyby(des, ~secondary_plus, ~round))
  wm <- nfhs2_weighted_mean(pooled, secondary_plus, by = "round", scale = 100)
  expect_equal(wm$secondary_plus, est$secondary_plus, tolerance = 1e-6)
})

test_that("women rows take v190 and v191 from hh_wealth by state, cluster and household", {
  db <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(db, shutdown = TRUE))
  DBI::dbWriteTable(db, "individual", data.frame(v024 = c(1, 2), v001 = 1, v002 = 1, v012 = 30))
  DBI::dbWriteTable(db, "hh_wealth", data.frame(hv024 = c(2, 1), hv001 = 1, hv002 = 1, wlthind5 = c(5, 1), wlthindf = c(0.9, -1)))
  local_mocked_bindings(
    .nfhs2_tbl = function(con, view) dplyr::tbl(db, view),
    .nfhs2_fields = function(con, view) DBI::dbListFields(db, view),
    nfhs2_views = function(con) "hh_wealth"
  )
  df <- dplyr::collect(.nfhs2_harm_tbl(NULL, "individual"))
  expect_equal(df$v190[order(df$v024)], c(1, 5))
  expect_equal(df$v191[order(df$v024)], c(-1, 0.9))
})
