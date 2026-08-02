# nfhs2

<!-- badges: start -->
<!-- badges: end -->

Query **NFHS-2** (National Family Health Survey, Round 2, 1998-99) unit-level
microdata in R via DuckDB and Parquet. Part of the
[indiastack](https://github.com/saketlab) family of survey packages, alongside
[`nfhs1`](https://nfhs1.saketlab.org), [`nfhs3`](https://nfhs3.saketlab.org),
[`nfhs4`](https://nfhs4.saketlab.org) and [`nfhs5`](https://nfhs5.saketlab.org).

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/nfhs2")
```

## Data setup (one time)

```r
library(nfhs2)
nfhs2_build(
  dta_root   = "/path/to/NFHS2",   # folder containing Births/, Individual/, ...
  output_dir = "~/data/nfhs2"
)
```

## Usage

```r
library(nfhs2)
library(dplyr)

options(nfhs2.data_dir = "~/data/nfhs2")
con <- nfhs2_connect()

# tables: births, children, household, household_member,
#         individual, heights_weights, village, wealth
nfhs2_tables(con)

nfhs2_table(con, "individual") |>
  filter(v025 == 1) |>
  select(caseid, v024, ssdist, v106) |>
  collect()

nfhs2_find(con, "contraception")
nfhs2_domains()                   # nutrition, reproductive_health, education,
                                  # marriage, births, wealth
nfhs2_domain(con, "reproductive_health")

nfhs2_disconnect(con)
```

## Full question wording

Recode variable labels are abbreviated (Stata caps them at 80 chars). 
We also bundle the NFHS-2 questionnaire instruments in the package itself:

```r
nfhs2_question_forms()                 # household / woman / man / biomarker (as available)
nfhs2_questions(form = "woman")        # all woman's-questionnaire questions
nfhs2_questions("drinking water")      # full wording + response codes for a topic
```


## License

MIT
