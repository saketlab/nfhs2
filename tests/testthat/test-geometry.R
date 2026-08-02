test_that("district geometry requires v024 as well as ssdist", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()

  # ssdist numbers districts within a state (1-63), so ssdist alone is not a
  # key: without v024 every state's district 5 would collide.
  only_ssdist <- data.frame(ssdist = 1:3, value = 1:3)
  expect_error(
    nfhs2_attach_geometry(only_ssdist, level = "district", data_dir = dir),
    "v024"
  )

  # With both keys present the argument check passes and it gets as far as
  # looking for the (absent) GeoJSON.
  both <- data.frame(v024 = 1:3, ssdist = 1:3, value = 1:3)
  expect_error(
    nfhs2_attach_geometry(both, level = "district", data_dir = dir),
    "GeoJSON not found"
  )
})

test_that("state geometry requires v024", {
  skip_if_not_installed("sf")
  dir <- withr::local_tempdir()
  expect_error(
    nfhs2_attach_geometry(data.frame(x = 1), level = "state", data_dir = dir),
    "v024"
  )
})

test_that("nfhs2_by_district groups by state and district together", {
  df <- dplyr::tibble(v024 = 1L, ssdist = 1L, v025 = 1L, hw5 = -100L)
  expect_setequal(dplyr::group_vars(nfhs2_by_district(df)), c("v024", "ssdist"))
  expect_equal(dplyr::group_vars(nfhs2_by_state(df)), "v024")
})
