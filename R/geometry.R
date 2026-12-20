# one download per GeoJSON per session
.nfhs2_geo_cache <- new.env(parent = emptyenv())

.nfhs2_read_geo <- function(path) {
  cached <- .nfhs2_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  .nfhs2_geo_cache[[path]] <- geo
  geo
}

.warn_if_dup <- function(x, message) {
  if (anyDuplicated(x)) cli::cli_warn(message)
}

.nfhs2_geo_paths <- function(bharatviz_dir = NULL, data_dir = NULL) {
  if (!is.null(data_dir)) {
    dd <- normalizePath(data_dir, mustWork = TRUE)
    return(list(state = file.path(dd, "nfhs2_states.geojson"), local_custom = TRUE))
  }
  bharatviz_dir <- bharatviz_dir %||% getOption("nfhs2.bharatviz_dir")
  file_st <- "India_NFHS4_states_simplified.geojson"
  if (!is.null(bharatviz_dir)) {
    p <- file.path(normalizePath(bharatviz_dir, mustWork = TRUE), "public", file_st)
    if (!file.exists(p)) cli::cli_abort("GeoJSON not found: {.path {p}}")
    return(list(state = p, local_custom = FALSE))
  }
  list(state = paste0("https://geo.bharatviz.org/geojsons/districts/", file_st), local_custom = FALSE)
}

# states made after NFHS-2, mapped to their NFHS-2 parent
.NFHS2_PARENT_STATES <- c(
  "Jharkhand" = "Bihar",
  "Chhattisgarh" = "Madhya Pradesh",
  "Uttarakhand" = "Uttar Pradesh",
  "Telangana" = "Andhra Pradesh",
  "Ladakh" = "Jammu & Kashmir"
)

.nfhs2_state_geo <- function(path) {
  cached <- .nfhs2_geo_cache[[path]]
  if (!is.null(cached)) {
    return(cached)
  }
  geo <- sf::st_read(path, quiet = TRUE)
  if (!"v024" %in% names(geo)) {
    nm_col <- intersect(c("state_name", "ST_NM", "NAME_1"), names(geo))[1]
    st <- suppressWarnings(nfhs2_state_label(geo[[nm_col]]))
    parent <- unname(.NFHS2_PARENT_STATES[st])
    st <- ifelse(is.na(parent), st, parent)
    geo$v024 <- .NFHS2_STATES$code[match(st, .NFHS2_STATES$name)]
  }
  .nfhs2_geo_cache[[path]] <- geo
  geo
}


#' Attach NFHS-2 geometry to a summarized data frame
#'
#' Joins state boundaries to a summarized data frame from [nfhs2_by_state()].
#' By default downloads simplified India state polygons from
#' [bharatviz](https://bharatviz.org) and maps modern split states back to
#' NFHS-2 (1998-99) parent-state codes (`v024`), for example Jharkhand to
#' Bihar. You can also supply a local round-specific
#' GeoJSON via `data_dir`.
#'
#' @param df Data frame with a numeric `v024` column (state).
#' @param level `"state"` (recommended) or `"district"`.
#' @param bharatviz_dir Optional path to a local bharatviz clone.
#' @param data_dir Optional local directory containing `nfhs2_states.geojson`
#'   (and `nfhs2_districts.geojson` if applicable).
#' @return An `sf` data frame with geometry and joined columns from `df`.
#' @export
nfhs2_attach_geometry <- function(df, level = c("state", "district"),
                                  bharatviz_dir = NULL, data_dir = NULL) {
  rlang::check_installed("sf", "to attach geometry.")
  level <- match.arg(level)

  if (level == "state") {
    if (!"v024" %in% names(df)) {
      cli::cli_abort(c(
        "x" = "Column {.code v024} is not in {.arg df}.",
        "i" = "For state-level geometry, {.arg df} must have a numeric {.code v024} column."
      ))
    }
    paths <- .nfhs2_geo_paths(bharatviz_dir = bharatviz_dir, data_dir = data_dir)
    if (isTRUE(paths$local_custom) && !file.exists(paths$state)) {
      cli::cli_abort("GeoJSON not found: {.path {paths$state}}")
    }
    state_geo <- .nfhs2_state_geo(paths$state)
    .warn_if_dup(df$v024, "{.arg df} has more than one row for a {.code v024}.")
    result <- dplyr::left_join(state_geo, df, by = "v024")
    join_key <- "v024"
  } else {
    if (!all(c("v024", "ssdist") %in% names(df))) {
      cli::cli_abort(c(
        "x" = "District-level geometry in NFHS-2 requires both {.code v024} and {.code ssdist}.",
        "i" = "{.code ssdist} restarts at 1 in every state, so {.code v024} must accompany it."
      ))
    }
    if (is.null(data_dir)) {
      cli::cli_abort(c(
        "x" = "District boundaries for NFHS-2 are not hosted remotely.",
        "i" = "Supply a round-appropriate {.file nfhs2_districts.geojson} via {.arg data_dir}."
      ))
    }
    geo_path <- file.path(normalizePath(data_dir, mustWork = TRUE), "nfhs2_districts.geojson")
    if (!file.exists(geo_path)) cli::cli_abort("GeoJSON not found: {.path {geo_path}}")
    dist_geo <- .nfhs2_read_geo(geo_path)
    result <- dplyr::left_join(dist_geo, df, by = c("v024", "ssdist"))
    join_key <- "ssdist"
  }

  n_matched <- length(intersect(unique(df[[join_key]]), unique(result[[join_key]])))
  cli::cli_alert_success(
    "Attached geometry: {nrow(result)} {level} feature(s). {n_matched} distinct {.code {join_key}} value(s) have data."
  )
  result
}
