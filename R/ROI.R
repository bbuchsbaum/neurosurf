#' Create an instance of class \code{\linkS4class{ROISurface}}
#'
#' @param geometry the parent geometry: an instance of class \code{SurfaceGeometry}
#' @param indices the parent surface indices
#' @param data the data values, numeric \code{vector}
#' @return an instance of class \code{ROISurface}
#' @examples
#' \donttest{
#' verts <- matrix(c(0,0,0,
#'                   1,0,0,
#'                   0,1,0), ncol=3, byrow=TRUE)
#' faces <- matrix(c(0L,1L,2L), ncol=3, byrow=TRUE)
#' geom <- SurfaceGeometry(verts, faces, "lh")
#'
#' ROISurface(geom, 1L, 1)
#'
#' try(ROISurface(geom, 4L, 1))      # out of range
#' try(ROISurface(geom, 1.5, 1))     # non-integer
#' }
#' @rdname ROISurface
#' @export
ROISurface <- function(geometry, indices, data) {
  all_nodes <- nodes(geometry)
  indices <- .coerce_surface_indices(indices)

  if (any(indices < 1L) || any(indices > length(all_nodes))) {
    stop("'indices' are out of bounds for provided 'geometry'")
  }

  vert <- vertices(geometry, indices)
  new("ROISurface", geometry=geometry, data=data, coords=vert, indices=indices)
}


#' Create an instance of class \code{\linkS4class{ROISurfaceVector}}
#'
#' @param geometry the parent geometry: an instance of class \code{SurfaceGeometry}
#' @param indices the parent surface indices
#' @param data the data values, a \code{matrix}
#' @return an instance of class \code{ROISurfaceVector}
#' @examples
#' \donttest{
#' verts <- matrix(c(0,0,0,
#'                   1,0,0,
#'                   0,1,0), ncol=3, byrow=TRUE)
#' faces <- matrix(c(0L,1L,2L), ncol=3, byrow=TRUE)
#' geom <- SurfaceGeometry(verts, faces, "lh")
#'
#' vec <- matrix(c(0.5, 1.5), nrow=1)
#' ROISurfaceVector(geom, c(1L,2L), vec)
#'
#' try(ROISurfaceVector(geom, c(1L,4L), vec))   # out of range
#' try(ROISurfaceVector(geom, c(1,2.5), vec))   # non-integer
#' }
#' @rdname ROISurfaceVector
#' @export
ROISurfaceVector <- function(geometry, indices, data) {
  all_nodes <- nodes(geometry)
  indices <- .coerce_surface_indices(indices)

  if (any(indices < 1L) || any(indices > length(all_nodes))) {
    stop("'indices' are out of bounds for provided 'geometry'")
  }

  vert <- vertices(geometry, indices)
  new("ROISurfaceVector", geometry=geometry, data=data, coords=vert, indices=indices)
}


#' @rdname as.matrix-methods
#' @export
setMethod(f="as.matrix", signature=signature(x = "ROISurfaceVector"), def=function(x) {
  as(x, "matrix")
})


#' Create a Region on Surface
#'
#' @description Creates a Region on a Surface from a radius and surface
#'
#' @param surf a \code{SurfaceGeometry}, \code{NeuroSurface} or
#'   \code{NeuroSurfaceVector}
#' @param index the index of the central surface node. Must be a numeric
#'   integer value within \code{1:length(nodes(surf))}.
#' @param radius the size in mm of the geodesic radius. Must be a single
#'   positive numeric value.
#' @param max_order optional maximum number of edges between \code{index} and a
#'   vertex of the disk. By default only \code{radius} limits the disk.
#' @details The igraph associated with \code{surf} must have an edge
#'   attribute named \code{dist} containing numeric weights with no
#'   \code{NA} values.
#' @return For a \code{SurfaceGeometry}, an \code{ROISurface} containing the
#'   vertices closer than \code{radius} to \code{index}, nearest first. For a
#'   \code{NeuroSurface} or \code{NeuroSurfaceVector}, an
#'   \code{ROISurfaceVector} with one row per data column and one column per
#'   vertex of the disk; vertices for which \code{surf} has no data are omitted.
#' @examples
#' geom <- example_surface_geometry()
#' indices(SurfaceDisk(geom, index = 1, radius = 1.2))
#'
#' surf <- NeuroSurface(geom, indices = 1:4, data = c(10, 20, 30, 40))
#' values(SurfaceDisk(surf, index = 1, radius = 1.2))
#' @importFrom assertthat assert_that
#' @importFrom igraph E V ego distances induced_subgraph V neighborhood
#' @rdname SurfaceDisk
#' @export
SurfaceDisk <- function(surf, index, radius, max_order=NULL) {
  has_data <- inherits(surf, "NeuroSurface") || inherits(surf, "NeuroSurfaceVector")
  if (!has_data && !inherits(surf, "SurfaceGeometry")) {
    stop("'surf' must be a SurfaceGeometry, NeuroSurface or NeuroSurfaceVector")
  }
  geom <- if (has_data) geometry(surf) else surf
  g <- graph(geom)

  assertthat::assert_that(length(index) == 1)
  assertthat::assert_that(is.numeric(index), index %% 1 == 0)
  assertthat::assert_that(index >= 1, index <= igraph::vcount(g))
  assertthat::assert_that(is.numeric(radius), length(radius) == 1, radius > 0)

  edgeWeights <- igraph::E(g)$dist
  assertthat::assert_that(!is.null(edgeWeights), !any(is.na(edgeWeights)))

  disk <- c(as.integer(index),
            findNeighbors(g, index, radius, edgeWeights, max_order))
  if (!has_data) {
    return(ROISurface(geom, indices = disk, data = rep(1, length(disk))))
  }

  disk <- disk[disk %in% indices(surf)]
  if (!length(disk)) {
    stop("'surf' has no data within 'radius' of vertex ", index)
  }
  data <- if (inherits(surf, "NeuroSurfaceVector")) {
    # One row per vertex of the geometry.
    t(as.matrix(surf@data[disk, , drop = FALSE]))
  } else {
    # One value per element of indices(surf).
    matrix(surf@data[match(disk, indices(surf))], nrow = 1L)
  }
  ROISurfaceVector(geom, indices = disk, data = data)
}


#' values
#'
#' @param x the object to extract values from
#' @param ... extra args
#' @rdname values
#' @importMethodsFrom neuroim2 values
#' @keywords internal
#' @noRd
roi_surface_matrix <- function(mat, refspace, indices, coords) {
  structure(mat,
            refspace=refspace,
            indices=indices,
            coords=coords,
            class=c("roi_surface_matrix", "matrix"))

}



#' Extract Data Values from Surface Objects
#'
#' @description
#' Extracts the data values associated with vertices in a surface object.
#'
#' @rdname values-methods
#' @param x the object to extract the values from
#' @param ... additional arguments
#' @return A numeric vector or matrix of data values
#' @export
setMethod("values", signature(x="ROISurface"),
          function(x, ...) {
            x@data
          })


#' values
#'
#' @rdname values-methods
#' @export
setMethod("values", signature(x="ROISurfaceVector"),
          function(x, ...) {
            x@data
          })


#' @rdname values-methods
#' @export
setMethod("values", signature(x="NeuroSurface"),
          function(x, ...) {
            x@data
          })




#' @rdname indices-methods
#' @export
setMethod("indices", signature(x="ROISurface"),
          function(x) {
            x@indices
          })

#' Extract Vertex Indices
#'
#' @description
#' Extracts the vertex indices from surface objects.
#'
#' @param x the object to extract indices from
#' @return An integer vector of vertex indices
#'
#' @rdname indices-methods
#' @export
setMethod("indices", signature(x="ROISurfaceVector"),
          function(x) {
            x@indices
          })


#' @export
#' @rdname coords-methods
setMethod(f="coords", signature=signature(x="ROISurface"),
          function(x) {
            x@coords
          })


#' Get Length of Surface Object
#'
#' @description
#' Returns the number of vertices in a surface object.
#'
#' @rdname length-methods
#' @param x the object to extract the length from
#' @return An integer giving the number of vertices
#' @export
setMethod(f="length", signature=signature(x="ROISurface"),
          function(x) {
            length(x@indices)
          })


#' Subset an ROISurface Object
#'
#' @description
#' Subsets an `ROISurface` object by selecting specific vertex indices.
#'
#' @param x The \code{ROISurface} object to subset.
#' @param i A numeric vector specifying the indices within the ROI to select.
#' @param j Missing (not used for this signature).
#' @param drop Missing or ANY (ignored, always returns an \code{ROISurface}).
#'
#' @return A new \code{ROISurface} object containing only the selected vertices
#'   and their associated data from the original ROI.
#'
#' @rdname sub-ROISurface
#' @export
#' @aliases [,ROISurface,numeric,missing,ANY-method
setMethod("[", signature=signature(x = "ROISurface", i = "numeric", j = "missing", drop = "ANY"),
          function (x, i, j, drop) {
            # Ensure indices are valid within the current ROI indices
            valid_internal_indices <- i[i > 0 & i <= length(x@indices)]
            if (length(valid_internal_indices) != length(i)) {
              warning("Some requested indices are out of bounds for this ROI.")
            }
            if (length(valid_internal_indices) == 0) {
              # Return an empty ROI if no valid indices selected
              return(ROISurface(x@geometry, integer(0), numeric(0)))
            }

            # Subset the original indices and data using the valid internal indices
            new_indices <- x@indices[valid_internal_indices]
            new_data <- x@data[valid_internal_indices]

            ROISurface(x@geometry, new_indices, new_data)
          })



#' @export
#' @rdname show-methods
setMethod("show", signature=signature(object = "ROISurface"),
          function (object) {
            cat("\n\n\tROISurface", "\n")
            cat("\tsize: ", length(object@indices), "\n")
            cat("\tdata type:", if (is.matrix(object@data)) "matrix" else "vector", "\n" )
            cat("\tdata dim:", if (is.matrix(object@data)) dim(object@data) else length(object@data), "\n" )
            cat("\tvertex center of mass: ", colMeans(object@coords), "\n")
          })
