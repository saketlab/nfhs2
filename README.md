# nfhs2 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs2 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs2/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs2/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs2.saketlab.org-blue)](https://nfhs2.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs2 is an R package for analysis of the unit-level data of the second
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-156.cfm) of India (NFHS-2, 1998-99),
covering 26 states (all 25 NFHS-1 states plus Sikkim). **All builds and analyses run
on laptops with `<8GB RAM`**. It has full
functional parity with `nfhs5` and reproduces official fact sheets. The
[`bharatversh`](https://github.com/saketlab/bharatversH) package pools it with
`nfhs1` to `nfhs5`.

## Get the data

The DHS Program gives NFHS-2 microdata only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 1998-99 datasets. Then download and build in one step (or run
`nfhs2_build()` if you already have the Stata DTA files):

```r
library(nfhs2)

# One-time guided DHS login setup inside R (no terminal needed; shared by nfhs1..nfhs5)
setup_dhsrc()

# One-step download (via DHS login) + build to Parquet and labels.duckdb
nfhs2_setup("~/data/nfhs2_dta", "~/data/nfhs2")

# Or build from Stata DTA files already on disk:
nfhs2_build(dta_root = "~/data/NFHS2", output_dir = "~/data/nfhs2")

# Inspect what is built
nfhs2_status("~/data/nfhs2")

# Download the official public NFHS-2 questionnaire PDFs and India Fact Sheet (no DHS login needed)
nfhs2_download_questionnaires("~/docs/nfhs2")
nfhs2_download_factsheet("~/docs/nfhs2")
```

All five packages (`nfhs1` through `nfhs5`) share one DHS login file by
default, so you only enter your DHS credentials once.

## Quickstart

```r
library(nfhs2)
library(dplyr)

con <- nfhs2_connect("~/data/nfhs2")

# Browse categorized research domains and harmonized fact sheet indicators
nfhs2_domain_info()
nfhs2_factsheet_indicators()

# Survey-weighted education estimate by state
options(survey.lonely.psu = "adjust")
edu <- nfhs2_domain(con, "education") |>
  collect() |>
  mutate(secondary_plus = as.integer(v106 >= 2))

design <- nfhs2_svydesign(edu)
by_state <- nfhs2_svyby(design, ~secondary_plus, ~v024) |>
  nfhs2_decode(con, v024, table = "individual")

nfhs2_plot_ranked_bar(by_state, secondary_plus) + scale_y_percent()
nfhs2_plot_map(by_state, secondary_plus, name = "% secondary+")

# Search variables and verbatim questionnaire wording
nfhs2_find(con, "education")
nfhs2_questions("drinking water")

nfhs2_disconnect(con)
```

## Cross-round analysis (NFHS-1 to NFHS-5)

The [`bharatversh`](https://github.com/saketlab/bharatversH) package pools and
compares `nfhs1` to `nfhs5`, and maps NFHS indicators to LASI Wave 1. Each round
package gives it the same harmonized rows with `nfhs2_harmonize()`:

```r
cons <- bharatversh::bharatversh_nfhs_connect(base_dir = "~/data")
pooled <- bharatversh::bharatversh_nfhs_pool(cons, "nutrition", era = "nfhs1")
nfhs2_svyby(nfhs2_svydesign(pooled), ~stunted, ~round)
bharatversh::bharatversh_nfhs_disconnect(cons)
```

## Memory (<8GB RAM)

Every operation in `nfhs2` runs on a laptop with **`<8GB RAM`**:

- **Queries (`nfhs2_connect()`)**: Run lazily in DuckDB with a default
  `memory_limit = "1GB"` and automatic disk spilling (`temp_directory`), so
  fact sheets, summaries, and joins never pull millions of rows into R RAM.
- **Builds (`nfhs2_build()`)**: Stream wide Stata `.DTA` files in bounded
  chunks (`chunk_bytes = 1e9`, `max_memory = "6GB"` guard), thus the peak
  memory stays below 8GB.

Read `vignette("getting-started")`, `vignette("data-preparation")`, and
`vignette("reproducing-factsheets")` for step-by-step guides.
