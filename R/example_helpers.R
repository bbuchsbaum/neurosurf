#' A tiny example surface
#'
#' A four-vertex left-hemisphere tetrahedron, small enough for examples and
#' tests. See \code{\link{load_fsaverage_std8}} for a cortical surface.
#'
#' @keywords internal
#' @return A \code{SurfaceGeometry} object.
#'
#' @examples
#' geom <- example_surface_geometry()
#' nodes(geom)
#'
#' @export
example_surface_geometry <- function() {
  verts <- matrix(c(
    0, 0, 0,
    1, 0, 0,
    0, 1, 0,
    0, 0, 1
  ), ncol = 3, byrow = TRUE)
  faces <- matrix(c(
    0L, 1L, 2L,
    0L, 1L, 3L,
    0L, 2L, 3L,
    1L, 2L, 3L
  ), ncol = 3, byrow = TRUE)
  SurfaceGeometry(verts, faces, hemi = "lh")
}
