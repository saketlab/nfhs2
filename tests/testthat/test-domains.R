test_that("nfhs2_domain_info and nfhs2_domains describe all domains with metadata", {
  info <- nfhs2_domain_info()
  expect_s3_class(info, "tbl_df")
  expect_equal(info$domain, nfhs2_domains())
  expect_identical(info, nfhs2_domains(details = TRUE))
  expect_true(all(c("domain", "category", "description", "view", "recode", "weight", "n_vars") %in% names(info)))
  expect_equal(info$recode[info$domain == "household"], "household")
  expect_true(all(c("nutrition", "anemia", "education", "wealth", "household", "village") %in% info$domain))
  expect_equal(info$weight[info$domain == "anemia"], "san005")
})

test_that("nfhs2_domain aborts when a required survey design column is missing", {
  con <- .nfhs2_bare_con("SELECT '1' AS caseid, 2 AS v024, 1 AS v025, 1000000 AS v005, 1 AS v021, 1 AS v106")
  expect_error(nfhs2_domain(con, "education"), "required")
})

test_that("nfhs2_domain returns lazy tbl by default, decodes when requested, and validates args", {
  con <- .nfhs2_test_fixture()
  lazy <- nfhs2_domain(con, "education", decode = FALSE)
  expect_s3_class(lazy, "tbl_lazy")
  expect_true(all(c("v005", "v021", "v022", "v106", "v133") %in% colnames(lazy)))

  dec <- nfhs2_domain(con, "education", decode = TRUE)
  expect_s3_class(dec, "tbl_df")
  expect_true(all(c("v024_label", "v025_label", "v106_label") %in% names(dec)))

  expect_error(nfhs2_domain(con, c("education", "marriage")), "domain")
  expect_error(nfhs2_domain(con, "not_a_domain"), "Unknown domain")
})
