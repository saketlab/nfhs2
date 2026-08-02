# NFHS-2 (1998-99, DHS-III recode). The woman's recode carries no wealth index
# (v190/v191) or anaemia (v457): the wealth index ships as a separate `wealth`
# table and there was no haemoglobin module. District is coded as `ssdist` in
# the woman's recode (NFHS-4 uses `sdistri`, NFHS-5 `sdist`).
.DOMAIN_BASE_VARS   <- c("caseid", "v024", "ssdist", "v025",
                          "v005", "v021", "v022")
.DOMAIN_BASE_DECODE <- c("v024", "ssdist", "v025")

NFHS2_DOMAINS <- list(
  nutrition = list(
    view = "mother_child",
    decode_table = "individual",
    vars = c(.DOMAIN_BASE_VARS,
      "hw5", "hw8", "hw11"         # stunting, underweight, wasting (SD x100)
    ),
    decode_vars = .DOMAIN_BASE_DECODE
  ),
  reproductive_health = list(
    view = "individual",
    decode_table = "individual",
    vars = c(.DOMAIN_BASE_VARS,
      "v012",                      # current age
      "v201",                      # children ever born
      "v312",                      # current contraceptive method
      "v302",                      # ever used contraception
      "v213"                       # currently pregnant
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v312")
  ),
  education = list(
    view = "individual",
    decode_table = "individual",
    vars = c(.DOMAIN_BASE_VARS,
      "v106", "v107",              # education level + highest year
      "v133"                       # education in single years
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v106")
  ),
  marriage = list(
    view = "individual",
    decode_table = "individual",
    vars = c(.DOMAIN_BASE_VARS,
      "v501",                      # marital status
      "v511",                      # age at first cohabitation (years)
      "v508",                      # date of first cohabitation (CMC)
      "v011",                      # woman's date of birth (CMC)
      "v012"                       # current age
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "v501")
  ),
  births = list(
    view = "births",
    decode_table = "births",
    vars = c(.DOMAIN_BASE_VARS,
      "bord",                      # birth order (chronological, 1=first born)
      "b4",                        # sex of child (1=male, 2=female)
      "b3",                        # date of birth (CMC)
      "b5",                        # child is alive (1=yes, 0=no)
      "b7"                         # age at death in months
    ),
    decode_vars = c(.DOMAIN_BASE_DECODE, "b4", "b5")
  ),
  wealth = list(
    view = "wealth",
    decode_table = "wealth",
    vars = c("whhid", "wlthindf", "wlthind5"),
    decode_vars = "wlthind5"
  )
)


#' List available research domains
#'
#' @return Character vector of domain names.
#' @export
#'
#' @examples
#' nfhs2_domains()
nfhs2_domains <- function() {
  names(NFHS2_DOMAINS)
}


#' Get a pre-selected variable set for a research domain
#'
#' Returns a tbl with the key variables for a topic area. `decode = TRUE`
#' (default) collects and adds `_label` columns for factor variables.
#' `decode = FALSE` returns a lazy `tbl_dbi` for grouped summaries where you
#' want DuckDB to do the aggregation before collecting.
#'
#' Every domain includes the three survey design variables (`v005`, `v021`,
#' `v022`) so you can pass the result directly to [nfhs2_svydesign()].
#'
#' @param con Connection from [nfhs2_connect()].
#' @param domain One of [nfhs2_domains()].
#' @param decode If `TRUE`, collects and decodes factor variables. If `FALSE`,
#'   returns a lazy `tbl_dbi` with raw numeric codes.
#'
#' @return `decode = FALSE`: lazy `tbl_dbi`. `decode = TRUE`: in-memory tibble
#'   with `_label` columns. For grouped summaries, use `decode = FALSE` and
#'   call [nfhs2_decode()] after `collect()`.
#'
#' @export
#'
#' @examples
#' \dontrun{
#' con <- nfhs2_connect("~/data/nfhs2")
#'
#' # Weighted stunting prevalence
#' nutrition <- nfhs2_domain(con, "nutrition", decode = FALSE) |>
#'   dplyr::filter(!is.na(hw5), hw5 > -600L) |>
#'   dplyr::collect() |>
#'   dplyr::mutate(stunted = as.integer(hw5 < -200L))
#'
#' design <- nfhs2_svydesign(nutrition)
#' survey::svymean(~stunted, design)
#'
#' # Stunting rate by urban/rural residence
#' nfhs2_domain(con, "nutrition", decode = FALSE) |>
#'   dplyr::filter(!is.na(hw5), !is.na(v025)) |>
#'   dplyr::group_by(v025) |>
#'   dplyr::summarise(pct_stunted = mean(as.integer(hw5 < -200L), na.rm = TRUE)) |>
#'   dplyr::collect() |>
#'   nfhs2_decode(con, v025, table = "individual")
#' }
nfhs2_domain <- function(con, domain, decode = TRUE) {
  if (!domain %in% names(NFHS2_DOMAINS)) {
    cli::cli_abort(c(
      "x" = "Unknown domain {.val {domain}}.",
      "i" = "Available: {.val {nfhs2_domains()}}"
    ))
  }

  spec <- NFHS2_DOMAINS[[domain]]
  lazy <- dplyr::tbl(con, spec$view)
  avail <- colnames(lazy)
  sel_vars <- spec$vars[spec$vars %in% avail]
  missing <- spec$vars[!spec$vars %in% avail]

  if (length(missing) > 0) {
    cli::cli_warn("Domain {.val {domain}}: variables not found and skipped: {.val {missing}}")
  }

  lazy <- dplyr::select(lazy, dplyr::all_of(sel_vars))

  if (!decode) {
    return(lazy)
  }

  for (v in spec$decode_vars) {
    if (v %in% sel_vars) {
      lazy <- nfhs2_decode(lazy, con, !!rlang::sym(v), table = spec$decode_table)
    }
  }
  dplyr::collect(lazy)
}
