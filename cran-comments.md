## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Notes for the reviewer

* The NFHS-2 microdata is available only to registered users of the DHS
  Program, and its terms do not allow redistribution.
  The package does not include the data. Tests and examples use small synthetic
  data. Examples that need the data run only when `getOption("nfhs2.data_dir")` is set.
* `\dontrun{}` is used only for examples that need a DHS account or that start a server.
* Nothing is written to the home directory by default. `nfhs2_install_cli()` writes
  only to the directory that the user gives, or after the user agrees in an
  interactive session.
