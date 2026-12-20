test_that("every NFHS-2 fact sheet indicator has unique ID/name, valid recode, and filters cleanly", {
  ind <- nfhs2_factsheet_indicators()
  expect_s3_class(ind, "tbl_df")
  expect_gte(nrow(ind), 20L)
  expect_false(anyDuplicated(ind$indicator) > 0)
  expect_false(anyDuplicated(ind$name) > 0)
  expect_false(anyNA(ind[c("indicator", "name", "topic", "label", "status")]))
  expect_true(all(ind$recode %in% names(.NFHS2_FS_RECODES)))
  expect_true(all(ind$status %in% c("reproduces", "close", "approximate")))

  fp <- nfhs2_factsheet_indicators(topic = "Family planning")
  expect_true(nrow(fp) > 0 && all(fp$topic == "Family planning"))
  expect_error(nfhs2_factsheet_indicators(topic = "Not a topic"), "Unknown topic")

  st <- nfhs2_factsheet_indicators(search = "stunting")
  expect_true("stunting" %in% st$name)

  anem <- nfhs2_factsheet_indicators(search = "anemia", fuzzy = TRUE)
  expect_true("similarity" %in% names(anem))
  expect_true("anaemia_women" %in% anem$name)
  expect_true(all(diff(anem$similarity) <= 0))
  meas <- nfhs2_factsheet_indicators(search = "measels", fuzzy = TRUE)
  expect_true("measles_1" %in% meas$name)
  expect_equal(nrow(nfhs2_factsheet_indicators(search = "xyzzyfoobar", fuzzy = TRUE)), 0L)
  expect_error(nfhs2_factsheet_indicators(search = "anemia", fuzzy = "yes"), "TRUE or FALSE")
  expect_error(nfhs2_factsheet_indicators(search = "anemia", fuzzy = TRUE, fuzzy_threshold = 2), "between 0 and 1")
})

test_that("nfhs2_factsheet computes indicators accurately in DuckDB and rejects rate numbers", {
  con <- .nfhs2_test_fixture()
  fs <- nfhs2_factsheet(con, indicators = c("women_10yrs_school", "contraception_modern", "institutional_births", "anaemia_women"))
  expect_s3_class(fs, "tbl_df")
  expect_true(all(c("indicator", "name", "topic", "label", "v024", "residence", "value", "n") %in% names(fs)))
  # 3 of every 4 women use a modern method: 75%
  mc_nat <- fs[fs$name == "contraception_modern" & is.na(fs$v024) & fs$residence == "total", ]
  expect_equal(mc_nat$value, 75)
  expect_equal(mc_nat$n, 20L)

  fp_fs <- nfhs2_factsheet(con, topic = "Family planning")
  expect_true(all(fp_fs$topic == "Family planning"))

  expect_error(nfhs2_factsheet(con, indicators = 22), "fertility")
  expect_error(nfhs2_factsheet(con, indicators = 26), "child_mortality")
  expect_error(.nfhs2_fs_resolve("stuntng"), "stunting")

  # electricity comes from the household recode, as in the fact sheets
  el <- nfhs2_factsheet(con, indicators = "electricity")
  el_nat <- el[is.na(el$v024) & el$residence == "total", ]
  expect_equal(el_nat$value, 50)
  expect_equal(el_nat$n, 20L)

  # child vaccination indicators restrict to living children age 12-23 months (16 of 20)
  vax <- nfhs2_factsheet(con, topic = "Child vaccination")
  vax_nat <- function(nm) vax[vax$name == nm & is.na(vax$v024) & vax$residence == "total", ]
  expect_equal(vax_nat("measles_1")$value, 50)
  expect_equal(vax_nat("measles_1")$n, 16L)
  expect_equal(vax_nat("bcg")$value, 75)
  expect_equal(vax_nat("penta_or_dpt_3")$value, 75)
  expect_equal(vax_nat("polio_3")$value, 50)
  expect_equal(vax_nat("fully_vaccinated")$value, 50)

  cs <- nfhs2_factsheet(con, indicators = c("caesarean_public", "caesarean_private"))
  expect_equal(cs$value[cs$name == "caesarean_public" & is.na(cs$v024) & cs$residence == "total"], 50)
  expect_equal(cs$value[cs$name == "caesarean_private" & is.na(cs$v024) & cs$residence == "total"], 100)

  pub_path <- system.file("extdata", "factsheet_published.csv", package = "nfhs2")
  expect_true(nzchar(pub_path) && file.exists(pub_path))
  pub <- utils::read.csv(pub_path, stringsAsFactors = FALSE)
  expect_true(all(c("indicator", "name", "residence", "published", "source") %in% names(pub)))
  expect_gt(nrow(pub), 10L)
})

test_that("nfhs2_explain describes every indicator offline and with counts online", {
  con <- .nfhs2_test_fixture()
  for (nm in nfhs2_factsheet_indicators()$name) {
    ex <- nfhs2_explain(nm)
    expect_s3_class(ex, "nfhs2_explain")
    expect_type(format(ex), "character")
  }
  ex_live <- nfhs2_explain("contraception_modern", con = con)
  expect_equal(ex_live$n, 20L)
  expect_equal(ex_live$value, 75)
  expect_output(print(ex_live), "75.0%")
})
