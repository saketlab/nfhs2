# cran-comments

## Test environments

* local: Ubuntu 24.04, R 4.6.1 -- `R CMD check --as-cran`

## R CMD check results

0 errors | 0 warnings | 1 note

```
* checking CRAN incoming feasibility ... NOTE
Maintainer: 'Saket Choudhary <saketc@iitb.ac.in>'

New submission

Found the following (possibly) invalid URLs:
  URL: https://github.com/saketlab/nfhs2
  URL: https://github.com/saketlab/nfhs2/issues
  URL: https://nfhs2.saketlab.org
```

"New submission" is expected for a first submission.

**The URLs above must be resolvable before submitting.** They currently return
404: the `saketlab/nfhs2` GitHub repository is not public and the pkgdown site
is not deployed. Either publish both (sibling packages already serve
<https://nfhs4.saketlab.org> and <https://nfhs5.saketlab.org>), or drop the
`URL:` and `BugReports:` fields from DESCRIPTION until they exist.

## Notes for the reviewer

The package is a query interface to National Family Health Survey Round 2
(1998-99) unit-level microdata. It ships **no** survey data: the microdata are
distributed by the DHS Program under a registration agreement and cannot be
redistributed. Users convert their own licensed Stata files with
`nfhs2_build()`.

Consequently every example that needs a data directory is wrapped in
`\dontrun{}` -- there is no data available on a check machine for them to run
against. Examples that do not need data (`nfhs2_domains()`, the CMC date
helpers, `nfhs2_questions()`) run normally, and the questionnaire text bundled
in `inst/extdata/` gives the test suite something real to exercise.

`nfhs2_svydesign()` sets `options(survey.lonely.psu = "adjust")` and leaves it
set. This is deliberate and cannot be scoped with `on.exit()`: the survey
package reads the option at *estimation* time, inside the user's later
`svymean()`/`svyby()` calls, not inside the constructor. The option is only set
when the user has not chosen a value, and the function reports when it does so.
