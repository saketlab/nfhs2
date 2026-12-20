# nfhs2 <img src="man/figures/logo.png" align="right" height="139" alt="nfhs2 logo" />

<!-- badges: start -->
[![R-CMD-check](https://github.com/saketlab/nfhs2/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/saketlab/nfhs2/actions/workflows/R-CMD-check.yaml)
[![pkgdown](https://img.shields.io/badge/docs-nfhs2.saketlab.org-blue)](https://nfhs2.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

nfhs2 is an R package for analysis of the unit-level data of the second
[National Family Health Survey](https://dhsprogram.com/methodology/survey/survey-display-156.cfm)
of India (NFHS-2, 1998-99). The survey covers 26 states: the 25 states of NFHS-1 and Sikkim.
The package finds variables, decodes value labels, sets up the survey design,
reproduces the official NFHS-2 Fact Sheet, and maps results by state. Builds and
analyses run on a laptop with 8 GB of RAM.

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs2")
```

## Get the data

The DHS Program gives NFHS-2 only to registered users. Register at the
[DHS Program](https://dhsprogram.com/data/dataset_admin/login_main.cfm) and
request the India 1998-99 datasets. Then download and build in one step:

```r
library(nfhs2)

# One time: save the DHS login. nfhs1 to nfhs5 share it
setup_dhsrc()

# Download the Stata files, then build the Parquet files and labels.duckdb
nfhs2_setup("~/data/nfhs2_dta", "~/data/nfhs2")

# Or build from Stata files that you already have
nfhs2_build(dta_root = "~/data/NFHS2", output_dir = "~/data/nfhs2")

# Show what is built
nfhs2_status("~/data/nfhs2")
```

The questionnaires and the fact sheet are public. They need no login:

```r
nfhs2_download_questionnaires("~/docs/nfhs2")
nfhs2_download_factsheet("~/docs/nfhs2")
```

## Quickstart

Women with secondary or higher education by state, with survey weights, 95%
confidence intervals and a map:

```r
library(nfhs2)
library(dplyr)

con <- nfhs2_connect("~/data/nfhs2")

options(survey.lonely.psu = "adjust")
design <- nfhs2_domain(con, "education") |>
  collect() |>
  mutate(secondary_plus = as.integer(v106 >= 2)) |>
  nfhs2_svydesign()

by_state <- nfhs2_svyby(design, ~secondary_plus, ~v024) |>
  nfhs2_decode(con, v024, table = "individual")

nfhs2_plot_ranked_bar(by_state, secondary_plus) + scale_y_percent()
nfhs2_plot_map(by_state, secondary_plus, name = "% secondary+")

nfhs2_disconnect(con)
```

## Find variables and indicators

```r
nfhs2_find(con, "education")                       # variable names and labels
nfhs2_find(con, "eduction", fuzzy = TRUE)          # accepts misspellings
nfhs2_questions("drinking water")                  # full questionnaire wording
nfhs2_domain_info()                                # sets of variables by topic
nfhs2_factsheet_indicators(search = "stunting")    # fact sheet indicators
nfhs2_explain("stunting")                          # definition of an indicator
```

## Command line

Install the `nfhs2` command one time from R. The directory must be on your `PATH`:

```r
nfhs2::nfhs2_install_cli("~/.local/bin")
```

```bash
# Search. These commands need no microdata
nfhs2 indicators stuntng --fuzzy
nfhs2 explain stunting
nfhs2 questions "drinking water" --limit 5

# Download and build
nfhs2 setup ~/data/nfhs2_dta ~/data/nfhs2
nfhs2 status

# Estimate from ~/data/nfhs2, $NFHS2_DATA_DIR or --data-dir
nfhs2 estimate stunting --sort desc --top 10
nfhs2 fertility --by state --tfr-only --sort desc --top 10
nfhs2 mortality --by residence --measure IMR,U5MR

# Export to CSV, TSV, JSON, Parquet or DuckDB
nfhs2 estimate stunting --out stunting_states.csv
```

`nfhs2 help` gives all commands and options.

## Other rounds and surveys

[bharatverse](https://bharatverse.saketlab.org) joins nfhs2 with `nfhs1`, `nfhs3`, `nfhs4` and `nfhs5`,
the Longitudinal Ageing Study in India and the National Sample Surveys. It tells you which
indicators are comparable. It also pools the NFHS rounds on common state borders:

```r
library(bharatverse)

cons <- connect_nfhs(base_dir = "~/data")
compare_nfhs(cons, indicators = "stunting")

pooled <- pool_nfhs(cons, "nutrition", era = "nfhs1")
nfhs2_svyby(nfhs2_svydesign(pooled), ~stunted, ~round)
disconnect_nfhs(cons)
```

## Memory

- **Queries (`nfhs2_connect()`)** run lazily in DuckDB with
  `memory_limit = "1GB"` and spill to `temp_directory`. Results stay in DuckDB
  until you call `collect()`.
- **Builds (`nfhs2_build()`)** read the Stata files in chunks
  (`chunk_bytes = 1e9`) and stop if the estimate exceeds `max_memory = "6GB"`.

## Learn more

- `vignette("getting-started")`: the sample design and survey weights.
- `vignette("data-preparation")`: download and build the data.
- `vignette("reproducing-factsheets")`: reproduce the official fact sheet.
