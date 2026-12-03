# weights are integers scaled by .NFHS2_WT_SCALE
.NFHS2_DESIGN <- list(
  individual = c(
    weight = "v005", psu = "v021", strata = "v022", state = "v024", dist = "ssdist",
    res = "v025", sweight = "sweight"
  ),
  household = c(
    weight = "hv005", psu = "hv021", strata = "hv022", state = "hv024", dist = "sdist",
    res = "hv025", sweight = "hv005"
  )
)

.NFHS2_WT_SCALE <- 1e6

.NFHS2_STATE_VARS <- unname(vapply(.NFHS2_DESIGN, `[[`, character(1), "state"))
