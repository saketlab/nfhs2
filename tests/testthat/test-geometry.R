test_that("district geometry requires v024 as well as ssdist", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  expect_error(nfhs2_attach_geometry(data.frame(ssdist = 1:3, value = 1:3), level = "district", data_dir = dir), "v024")
  expect_error(nfhs2_attach_geometry(data.frame(v024 = 1:3, ssdist = 1:3, value = 1:3), level = "district", data_dir = dir), "GeoJSON not found")
})

test_that("state geometry requires v024 and by_district groups by state + ssdist", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  expect_error(nfhs2_attach_geometry(data.frame(x = 1), level = "state", data_dir = dir), "v024")
  df <- dplyr::tibble(v024 = 2L, ssdist = 1L, v025 = 1L, hw5 = -100L)
  expect_setequal(dplyr::group_vars(nfhs2_by_district(df)), c("v024", "ssdist"))
  expect_equal(dplyr::group_vars(nfhs2_by_state(df)), "v024")
})
