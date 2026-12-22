#' @useDynLib neurosurf, .registration = TRUE
#' @importFrom Rcpp sourceCpp
NULL

.onLoad <- function(libname, pkgname) {
  # Default to rgl's NULL device in batch sessions, where opening an OpenGL
  # window can crash R when there is no display. A device the user chose, by
  # option or by rgl's own environment variable, is left alone.
  if (!interactive() && is.null(getOption("rgl.useNULL")) &&
      !nzchar(Sys.getenv("RGL_USE_NULL"))) {
    options(rgl.useNULL = TRUE)
  }
}
