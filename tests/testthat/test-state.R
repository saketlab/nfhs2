test_that("nfhs2_state reports every lifecycle state cleanly without crashing", {
  withr::local_options(nfhs2.dhsrc = tempfile(), nfhs2.data_dir = NULL, nfhs.non_interactive = TRUE)
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA, DHS_PROJECT = NA)

  st0 <- nfhs2_state(data_dir = tempfile(), dta_dir = tempfile())
  expect_s3_class(st0, "nfhs2_state")
  expect_s3_class(st0, "nfhs_state")
  expect_equal(st0$state, "uninitialized")
  expect_false(st0$ready)
  expect_equal(st0$runtime$mode, "headless")
  expect_false(st0$runtime$can_prompt)
  expect_output(print(st0), "nfhs2_state: uninitialized")

  withr::with_envvar(c(DHS_EMAIL = "user@example.org", DHS_PASSWORD = "secret"), {
    st_auth <- nfhs2_state(data_dir = tempfile(), dta_dir = tempfile())
    expect_equal(st_auth$state, "auth_ready")
    expect_false(any(grepl("secret", unlist(st_auth), fixed = TRUE)))
  })

  dta_dir <- withr::local_tempdir()
  file.create(file.path(dta_dir, basename("Individual/IAIR42FL.DTA")))
  st_rp <- nfhs2_state(data_dir = tempfile(), dta_dir = dta_dir)
  expect_equal(st_rp$state, "raw_partial")

  for (p in basename(.NFHS2_DTA_RELPATHS)) file.create(file.path(dta_dir, p))
  st_rr <- nfhs2_state(data_dir = tempfile(), dta_dir = dta_dir)
  expect_equal(st_rr$state, "raw_ready")

  con <- .nfhs2_test_fixture()
  st_con <- nfhs2_state(con = con)
  expect_equal(st_con$state, "connected")
  expect_true(st_con$ready)

  nfhs2_disconnect(con)
  expect_no_error(nfhs2_disconnect(con))
  st_disc <- nfhs2_state(con = con)
  expect_equal(st_disc$state, "disconnected")
  expect_error(nfhs2_table(con, "individual"), class = "nfhs2_con_closed")
  expect_error(nfhs2_domain(con, "education"), class = "nfhs2_con_closed")
  expect_error(nfhs2_factsheet(con, indicators = "contraception_modern"), class = "nfhs2_con_closed")
  expect_error(nfhs2_table(list(), "individual"), class = "nfhs2_con_invalid")
})

test_that("headless mode, resolve_view status enum, and MCP suppression metadata work cleanly", {
  withr::local_options(nfhs.non_interactive = TRUE, nfhs2.dhsrc = tempfile())
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA)
  expect_false(.nfhs2_can_prompt())
  expect_error(.nfhs2_dhs_login(NULL, NULL, NULL), class = "nfhs2_login_missing")

  con <- .nfhs2_test_fixture()
  expect_equal(.resolve_view(con, character())$status, "empty")
  expect_equal(.resolve_view(con, "nonexistent_var_xyz")$status, "unresolved")
  expect_equal(.resolve_view(con, "v024")$status, "ambiguous")
  expect_equal(.resolve_view(con, "v024", preferred_table = "individual")$status, "resolved")
  expect_equal(.resolve_view(con, "v024", preferred_table = "nope")$status, "invalid_table")

  mcon <- .nfhs2_bare_con(
    "SELECT printf('c%02d', i) AS caseid, CASE WHEN i < 8 THEN 2 ELSE 3 END AS v024,
            101 AS ssdist, 1 AS v025, 
            1000000 AS v005, i + 1 AS v021, 1 AS v022, 2 AS v106, 2 AS v107, i + 1 AS v133
     FROM range(10) t(i)"
  )
  withr::local_options(nfhs2.mcp.min_cell_n = 3)
  res <- nfhs2_mcp_summary_stats(mcon, "education", "v133", group_var = "v024")
  sup <- attr(res, "mcp_suppression")
  expect_equal(sup$n_primary_suppressed, 1L)
  expect_equal(sup$n_secondary_suppressed, 1L)
  expect_equal(sup$n_released, 0L)
})

test_that("setup_dhsrc configures shared dhsrc cleanly inside R", {
  rc <- withr::local_tempfile()
  withr::local_options(nfhs2.dhsrc = rc, nfhs.non_interactive = TRUE)
  withr::local_envvar(DHS_EMAIL = NA, DHS_PASSWORD = NA, DHS_PROJECT = NA)

  expect_error(setup_dhsrc(), class = "nfhs2_login_missing")
  out <- suppressMessages(setup_dhsrc(
    email = "user@example.org", password = "pw=123", project = "India Health",
    verify = FALSE
  ))
  expect_identical(out, path.expand(rc))
  expect_equal(nfhs2_state(data_dir = tempfile(), dta_dir = tempfile())$state, "auth_ready")
  expect_error(setup_dhsrc(email = "a@b.org", password = "x", verify = FALSE, overwrite = FALSE), "already exists")
  skip_on_os("windows")
  expect_equal(as.character(file.mode(rc)), "600")
})
