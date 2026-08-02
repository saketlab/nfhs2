.onLoad <- function(libname, pkgname) {
  op <- options()
  op_nfhs2 <- list(
    nfhs2.data_dir = NULL
  )
  to_set <- !(names(op_nfhs2) %in% names(op))
  if (any(to_set)) options(op_nfhs2[to_set])
  invisible()
}
