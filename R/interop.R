# bharatversh pools these rows; every nfhsX_harmonize() returns the same columns
# NFHS-2 sources: wealth from hh_wealth, raw hemoglobin s902, NCHS z-scores without hw70-hw72, v626 for unmet need


# integer codes; bharatversh computes round_num * 1e7 + psu
.nfhs2_int_code <- function(x) {
  if (is.numeric(x) || all(is.na(x))) {
    return(as.integer(x))
  }
  x <- as.character(x)
  as.integer(match(x, sort(unique(x[!is.na(x)]))))
}


# the women's recode has no v190/v191; take them from the household wealth table
.nfhs2_harm_tbl <- function(con, view) {
  tbl <- .nfhs2_tbl(con, view)
  if ("v190" %in% colnames(tbl) || !"hh_wealth" %in% nfhs2_views(con)) {
    return(tbl)
  }
  w <- dplyr::select(.nfhs2_tbl(con, "hh_wealth"),
    v024 = "hv024", v001 = "hv001", v002 = "hv002", v190 = "wlthind5", v191 = "wlthindf"
  )
  dplyr::left_join(tbl, w, by = c("v024", "v001", "v002"))
}


#' Harmonized rows of one domain for cross-round pooling
#'
#' Returns one domain with the column names and 0/1 coding that
#' `nfhs1_harmonize()` to `nfhs5_harmonize()` share. The cross-round
#' functions in the `bharatversh` package (`bharatversh_nfhs_pool()`,
#' `bharatversh_nfhs_compare()`) call it for each round.
#'
#' NFHS-2 has some round-specific sources. Wealth (`v190`, `v191`) comes from
#' the separate `hh_wealth` table, joined on state, cluster and household.
#' `cooking_fuel_code` is `sh37`, with NFHS-2 codes.
#'
#' @param con Connection from [nfhs2_connect()].
#' @param domain One of `"nutrition"`, `"anemia"`, `"education"`, `"wealth"`,
#'   `"reproductive_health"`, `"marriage"`, `"births"`, `"household"`.
#' @return A tibble with `round`, `round_num`, `survey_year`, `state` (NFHS-2
#'   label), `region`, `residence`, `weight` (already divided by `1e6`), `psu`,
#'   `strata` (integer codes) and the domain columns.
#' @examplesIf !is.null(getOption("nfhs2.data_dir"))
#' con <- nfhs2_connect()
#' df <- nfhs2_harmonize(con, "anemia")
#' nfhs2_disconnect(con)
#' @export
nfhs2_harmonize <- function(con,
                            domain = c(
                              "nutrition", "anemia", "education", "wealth",
                              "reproductive_health", "marriage", "births", "household"
                            )) {
  domain <- match.arg(domain)

  pick_col <- function(df, name) {
    if (name %in% names(df)) df[[name]] else rep(NA_real_, nrow(df))
  }

  # NFHS-2 stores the PSU in v021 and hv021; no fallback
  design_cols <- function(recode) {
    .NFHS2_DESIGN[[recode]][c("state", "res", "weight", "psu", "strata")]
  }

  meta_cols <- function(df, d) {
    st_code <- pick_col(df, d[["state"]])
    res_code <- pick_col(df, d[["res"]])
    wt_val <- pick_col(df, d[["weight"]])
    psu_val <- pick_col(df, d[["psu"]])
    str_val <- pick_col(df, d[["strata"]])
    # label the few distinct codes, not every row
    u <- unique(st_code)
    i <- match(st_code, u)
    tibble::tibble(
      round = rep("NFHS-2", nrow(df)),
      round_num = rep(2L, nrow(df)),
      survey_year = rep("1998-99", nrow(df)),
      state = as.character(nfhs2_state_label(u))[i],
      region = as.character(nfhs2_region(u))[i],
      residence = c("Urban", "Rural")[match(res_code, 1:2)],
      weight = as.numeric(wt_val) / .NFHS2_WT_SCALE,
      psu = .nfhs2_int_code(psu_val),
      strata = .nfhs2_int_code(str_val)
    )
  }

  if (domain == "household") {
    src_tbl <- if ("hh_wealth" %in% nfhs2_views(con)) "hh_wealth" else "household"
    avail <- .nfhs2_fields(con, src_tbl)
    d <- design_cols("household")
    want <- intersect(c(d, "hv206", "hv201", "hv205", "sh37", "wlthind5", "wlthindf"), avail)
    df <- dplyr::collect(dplyr::select(.nfhs2_tbl(con, src_tbl), dplyr::all_of(want)))
    base <- meta_cols(df, d)
    hv206 <- pick_col(df, "hv206")
    return(dplyr::bind_cols(base, tibble::tibble(
      electricity = ifelse(hv206 %in% c(0, 1), as.integer(hv206 == 1), NA_integer_),
      drinking_water_code = as.integer(pick_col(df, "hv201")),
      toilet_code = as.integer(pick_col(df, "hv205")),
      cooking_fuel_code = as.integer(pick_col(df, "sh37")),
      wealth_quintile = as.integer(pick_col(df, "wlthind5")),
      wealth_score = as.numeric(pick_col(df, "wlthindf"))
    )))
  }

  if (domain == "nutrition") {
    src <- .nfhs2_harm_tbl(con, "mother_child")
    avail <- colnames(src)
    d <- design_cols("individual")
    want <- intersect(c(d, "v190", "v445", "hw1", "hw70", "hw71", "hw72", "hw5", "hw8", "hw11"), avail)
    df <- dplyr::collect(dplyr::select(src, dplyr::all_of(want)))
    base <- meta_cols(df, d)
    use_who <- "hw70" %in% names(df)
    haz_raw <- if (use_who) pick_col(df, "hw70") else pick_col(df, "hw5")
    waz_raw <- if (use_who) pick_col(df, "hw71") else pick_col(df, "hw8")
    whz_raw <- if (use_who) pick_col(df, "hw72") else pick_col(df, "hw11")
    v445 <- pick_col(df, "v445")
    return(dplyr::bind_cols(base, tibble::tibble(
      age_months = as.integer(pick_col(df, "hw1")),
      haz = nfhs2_zscore(haz_raw),
      waz = nfhs2_zscore(waz_raw),
      whz = nfhs2_zscore(whz_raw),
      stunted = nfhs2_zscore_below(haz_raw),
      underweight = nfhs2_zscore_below(waz_raw),
      wasted = nfhs2_zscore_below(whz_raw),
      zscore_ref = rep(if (use_who) "WHO" else "NCHS", nrow(df)),
      mother_bmi = ifelse(!is.na(v445) & v445 > 0 & v445 < 9990, as.numeric(v445) / 100, NA_real_),
      wealth_quintile = as.integer(pick_col(df, "v190"))
    )))
  }

  if (domain == "births") {
    src <- .nfhs2_harm_tbl(con, "births")
    avail <- colnames(src)
    d <- design_cols("individual")
    want <- intersect(c(d, "v008", "v190", "bord", "b3", "b4", "b5", "b7"), avail)
    df <- dplyr::collect(dplyr::select(src, dplyr::all_of(want)))
    base <- meta_cols(df, d)
    v008 <- pick_col(df, "v008")
    b3 <- pick_col(df, "b3")
    b4 <- pick_col(df, "b4")
    b5 <- pick_col(df, "b5")
    b7 <- pick_col(df, "b7")
    age_m <- v008 - b3
    return(dplyr::bind_cols(base, tibble::tibble(
      birth_order = as.integer(pick_col(df, "bord")),
      sex = ifelse(b4 == 1, "Male", ifelse(b4 == 2, "Female", NA_character_)),
      male = ifelse(b4 %in% c(1, 2), as.integer(b4 == 1), NA_integer_),
      birth_year = as.integer(nfhs2_cmc_year(b3)),
      birth_month = as.integer(nfhs2_cmc_month(b3)),
      alive = ifelse(b5 %in% c(0, 1), as.integer(b5 == 1), NA_integer_),
      age_at_death_months = as.numeric(b7),
      died_infant = nfhs2_died_before(b5, b7, age_m, 12L),
      died_under5 = nfhs2_died_before(b5, b7, age_m, 60L),
      wealth_quintile = as.integer(pick_col(df, "v190"))
    )))
  }

  if (domain == "anemia") {
    src <- .nfhs2_harm_tbl(con, "individual")
    avail <- colnames(src)
    d <- design_cols("individual")
    want <- intersect(c(d, "san005", "v012", "v213", "s902", "v190"), avail)
    df <- dplyr::collect(dplyr::select(src, dplyr::all_of(want)))
    if ("san005" %in% names(df) && any(!is.na(df$san005))) d[["weight"]] <- "san005"
    base <- meta_cols(df, d)
    hb <- pick_col(df, "s902")
    preg <- pick_col(df, "v213")
    valid_hb <- !is.na(hb) & hb > 20 & hb < 250
    cutoff <- ifelse(!is.na(preg) & preg == 1, 110, 120)
    anem_lvl <- dplyr::case_when(
      !valid_hb ~ NA_integer_,
      hb < 70 ~ 1L,
      hb < 100 ~ 2L,
      hb < cutoff ~ 3L,
      TRUE ~ 4L
    )
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      anemia_level = anem_lvl,
      anemic = nfhs2_anemic(anem_lvl),
      wealth_quintile = as.integer(pick_col(df, "v190"))
    )))
  }

  src <- .nfhs2_harm_tbl(con, "individual")
  avail <- colnames(src)
  extra <- switch(domain,
    education = c("v012", "v190", "v106", "v133"),
    wealth = c("v012", "v190", "v191"),
    reproductive_health = c("v012", "v190", "v201", "v213", "v312", "v313", "v626"),
    marriage = c("v012", "v190", "v501", "v511")
  )
  d <- design_cols("individual")
  want <- intersect(c(d, extra), avail)
  df <- dplyr::collect(dplyr::select(src, dplyr::all_of(want)))
  base <- meta_cols(df, d)
  wq <- as.integer(pick_col(df, "v190"))

  if (domain == "education") {
    v106 <- pick_col(df, "v106")
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      education_level = as.integer(v106),
      schooling_years = as.integer(pick_col(df, "v133")),
      secondary_plus = ifelse(v106 %in% 0:3, as.integer(v106 >= 2), NA_integer_),
      wealth_quintile = wq
    )))
  }
  if (domain == "wealth") {
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      wealth_quintile = wq,
      wealth_score = as.numeric(pick_col(df, "v191"))
    )))
  }
  if (domain == "reproductive_health") {
    v213 <- pick_col(df, "v213")
    v312 <- pick_col(df, "v312")
    v313 <- pick_col(df, "v313")
    unmet <- pick_col(df, "v626")
    if ("v313" %in% names(df)) {
      mod_contra <- ifelse(v313 %in% 0:3, as.integer(v313 == 3), NA_integer_)
      any_contra <- ifelse(v313 %in% 0:3, as.integer(v313 > 0), NA_integer_)
    } else {
      mod_contra <- ifelse(!is.na(v312), as.integer(v312 %in% c(1, 2, 3, 5, 6, 7, 11, 13, 14, 16, 17, 18, 20)), NA_integer_)
      any_contra <- ifelse(!is.na(v312), as.integer(v312 > 0), NA_integer_)
    }
    return(dplyr::bind_cols(base, tibble::tibble(
      age = as.integer(pick_col(df, "v012")),
      children_ever_born = as.integer(pick_col(df, "v201")),
      currently_pregnant = ifelse(v213 %in% c(0, 1), as.integer(v213 == 1), NA_integer_),
      modern_contraception = mod_contra,
      any_contraception = any_contra,
      unmet_need = ifelse(!is.na(unmet), as.integer(unmet %in% c(1, 2)), NA_integer_),
      wealth_quintile = wq
    )))
  }
  # marriage
  v511 <- pick_col(df, "v511")
  dplyr::bind_cols(base, tibble::tibble(
    age = as.integer(pick_col(df, "v012")),
    marital_status = as.integer(pick_col(df, "v501")),
    age_first_cohabitation = as.integer(v511),
    married_before_18 = ifelse(!is.na(v511), as.integer(v511 < 18), NA_integer_),
    wealth_quintile = wq
  ))
}
