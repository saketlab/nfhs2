# Geographic join keys. `ssdist` numbers districts *within* a state (1-63) and
# carries no value labels, so the state code is always part of the district
# key -- joining on ssdist alone would match Uttar Pradesh's district 5 to
# every other state's district 5. NFHS-4/5 differ: their sdistri/sdist codes
# are globally unique.
NFHS2_GEO_KEYS <- list(
  state    = "v024",
  district = c("v024", "ssdist")
)


#' Attach NFHS-2 geometry to a summarised data frame
#'
#' Joins state or district boundaries to a data frame produced by
#' `nfhs2_by_state()` or `nfhs2_by_district()`. Returns an `sf` object
#' ready for `ggplot2::geom_sf()`.
#'
#' ## Geometry source
#'
#' Looks for corrected GeoJSON files (`nfhs2_states.geojson`,
#' `nfhs2_districts.geojson`) in the data directory set by
#' [nfhs2_connect()] or `options(nfhs2.data_dir = ...)`. These files are
#' produced by `inst/scripts/build_geometry.R`, which downloads the
#' bharatviz.org originals and applies fixes:
#'
#' * Adds numeric `v024` state codes for direct joins
#' * Renames `reg_code` to `ssdist` to match the DTA variable
#' * Fixes UP Hamirpur (`reg_code` 28 -> 168)
#' * Normalises state names ("Himanchal" -> "Himachal", "&" -> "and",
#'   "New Delhi" -> "Delhi")
#'
#' ## Join keys
#'
#' * state: joins on `v024` (DHS state code, 1-36)
#' * district: joins on `v024` + `ssdist`. `ssdist` numbers districts within
#'   a state (1-63) rather than globally, so the state code is part of the key.
#'
#' @param df Data frame with a `v024` column (state), or both `v024` and
#'   `ssdist` (district). Typically the result of a `collect()` +
#'   `nfhs2_by_state()` or `nfhs2_by_district()` pipeline.
#' @param level `"state"` or `"district"`.
#' @param data_dir Directory containing the corrected GeoJSON files. Defaults
#'   to `getOption("nfhs2.data_dir")`.
#'
#' @return An `sf` data frame: one row per geographic unit, geometry column
#'   attached, columns from `df` added. Units without a match in `df` have `NA`
#'   for the data columns (so every map feature is drawn).
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#'
#' # State map of stunting prevalence
#' pct_stunted <- nfhs2_domain(con, "nutrition", decode = FALSE) |>
#'   nfhs2_by_state() |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE) * 100) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs2_attach_geometry(pct_stunted, level = "state",
#'                                 data_dir = "~/data/nfhs2")
#'
#' ggplot2::ggplot(map_sf, ggplot2::aes(fill = pct_stunted)) +
#'   ggplot2::geom_sf(colour = "white", linewidth = 0.3) +
#'   ggplot2::scale_fill_distiller(palette = "YlOrRd", direction = 1) +
#'   theme_nfhs2()
#'
#' # District map
#' edu_dist <- nfhs2_domain(con, "education", decode = FALSE) |>
#'   nfhs2_by_district() |>
#'   dplyr::summarise(mean_schooling = mean(v133, na.rm = TRUE)) |>
#'   dplyr::collect()
#'
#' map_sf <- nfhs2_attach_geometry(edu_dist, level = "district",
#'                                 data_dir = "~/data/nfhs2")
#' }
nfhs2_attach_geometry <- function(df, level = c("state", "district"),
                                  data_dir = getOption("nfhs2.data_dir")) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort(c(
      "x" = "Package {.pkg sf} is required for geometry attachment.",
      "i" = "Install it with {.code install.packages(\"sf\")}."
    ))
  }

  level <- match.arg(level)

  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "x" = "{.arg data_dir} is NULL.",
      "i" = "Set it with {.code options(nfhs2.data_dir = '/path/to/nfhs2')}",
      "i" = "or pass it explicitly."
    ))
  }
  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  by <- NFHS2_GEO_KEYS[[level]]
  missing_keys <- setdiff(by, names(df))
  if (length(missing_keys) > 0) {
    cli::cli_abort(c(
      "x" = "Column{?s} {.code {missing_keys}} not found in {.arg df}.",
      "i" = "{level}-level geometry joins on {.code {by}}.",
      "i" = "Use {.code nfhs2_by_{level}()} before {.fn dplyr::summarise}."
    ))
  }

  geo_path <- file.path(data_dir, sprintf("nfhs2_%ss.geojson", level))
  .check_geo_file(geo_path)

  geo <- sf::st_read(geo_path, quiet = TRUE)
  result <- dplyr::left_join(geo, df, by = by)

  # Count on the full key: ssdist alone would over-report, since it repeats
  # across states.
  key_of <- function(x) do.call(paste, c(unname(as.list(x[by])), sep = "\r"))
  n_matched <- sum(key_of(df) %in% key_of(sf::st_drop_geometry(result)))
  cli::cli_alert_success(
    "Geometry attached: {nrow(result)} {level} feature(s), {n_matched} of {nrow(df)} data rows matched."
  )

  result
}


.check_geo_file <- function(path) {
  if (!file.exists(path)) {
    cli::cli_abort(c(
      "x" = "GeoJSON not found: {.path {path}}",
      "i" = "Run {.code Rscript inst/scripts/build_geometry.R --output_dir <data_dir>} to create it."
    ))
  }
}
