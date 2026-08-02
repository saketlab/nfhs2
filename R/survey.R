#' Create a survey design from NFHS-2 data
#'
#' Wraps [survey::svydesign()] with the correct configuration for NFHS-2:
#' stratified two-stage cluster sampling with PSU IDs nested within strata.
#'
#' The data frame must contain `v005` (sample weight), `v021` (PSU), and
#' `v022` (stratum). All [nfhs2_domain()] results include these columns.
#'
#' ## Design variables
#'
#' * `v005`: sample weight (integer; divide by 1e6 for the probability weight).
#' * `v021`: primary sampling unit (PSU/cluster).
#' * `v022`: sampling stratum (state crossed with urban/rural).
#'
#' `nest = TRUE` is required because PSU IDs restart within each stratum, not
#' globally across the sample.
#'
#' ## Lonely PSUs
#'
#' Several NFHS-2 strata have only one PSU (small states and Union Territories
#' with a single cluster). By default, the `survey` package throws an error for
#' such strata. If you have not set `survey.lonely.psu` yourself, this function
#' sets it to `"adjust"` and says so. The option has to stay set after the call
#' because it is read at estimation time by `svymean()`/`svyby()`, not here.
#' `"adjust"` treats the lone PSU as deviating zero from the stratum mean, so
#' it contributes nothing to that stratum's variance. A value you set yourself
#' is never overridden.
#'
#' @param df A collected data frame with columns `v005`, `v021`, and `v022`.
#'   Typically the result of [nfhs2_domain()] or [nfhs2_table()] followed by
#'   [dplyr::collect()].
#'
#' @return A [survey::svydesign] object. Pass to [survey::svymean()],
#'   [survey::svyby()], [survey::svyglm()], and related functions.
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#' nutrition <- nfhs2_domain(con, "nutrition", decode = FALSE) |>
#'   dplyr::filter(!is.na(hw5), hw5 > -600L) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(stunted = as.integer(hw5 < -200L))
#'
#' design <- nfhs2_svydesign(nutrition)
#'
#' # Weighted national prevalence with design-based SE
#' survey::svymean(~stunted, design)
#'
#' # By urban/rural
#' survey::svyby(~stunted, ~v025, design, survey::svymean)
#'
#' # Survey-weighted logistic regression
#' fit <- survey::svyglm(
#'   stunted ~ v025,
#'   design = design,
#'   family = quasibinomial()
#' )
#' }
nfhs2_svydesign <- function(df) {
  rlang::check_installed("survey", reason = "for survey-weighted analysis")

  needed <- c("v005", "v021", "v022")
  missing_cols <- needed[!needed %in% names(df)]
  if (length(missing_cols) > 0) {
    cli::cli_abort(c(
      "x" = "Column{?s} not found in {.arg df}: {.val {missing_cols}}.",
      "i" = "All {.fn nfhs2_domain} results include these columns.",
      "i" = "For {.fn nfhs2_table} queries, add {.code select(..., v005, v021, v022)}."
    ))
  }

  # svymean/svyby read this at estimation time, not here, so it must outlive
  # the call. survey sets "fail" on load; treat that and unset as "not chosen".
  current <- getOption("survey.lonely.psu")
  if (is.null(current) || identical(current, "fail")) {
    options(survey.lonely.psu = "adjust")
    cli::cli_inform(
      "Set {.code options(survey.lonely.psu = \"adjust\")}: NFHS-2 has single-PSU strata."
    )
  }

  survey::svydesign(
    ids     = ~v021,
    strata  = ~v022,
    weights = ~ I(v005 / 1e6),
    data    = df,
    nest    = TRUE
  )
}
