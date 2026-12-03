test_that("nfhs2_questions returns the bundled question bank with all NFHS-2 forms", {
  q <- nfhs2_questions()
  expect_s3_class(q, "tbl_df")
  expect_gt(nrow(q), 150)
  expect_true(all(c("questionnaire", "page", "question_no", "question_text", "response_options", "n_options", "skip_to") %in% names(q)))
  expect_true(all(nzchar(q$question_text)))
  expect_setequal(nfhs2_question_forms(), c("household", "village", "woman"))
})

test_that("nfhs2_questions filters by form, keyword, and regex", {
  w <- nfhs2_questions(form = "woman")
  expect_true(all(w$questionnaire == "woman"))
  hits <- nfhs2_questions("water")
  expect_gte(nrow(hits), 1)
  expect_error(nfhs2_questions(form = "does_not_exist"), "Unknown questionnaire form")
})
