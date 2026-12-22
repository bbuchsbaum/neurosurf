#' @noRd
#' @keywords internal
.resample <- function(x, ...) x[sample.int(length(x), ...)]

# Neighbourhoods of every searchlight centre, computed once.
#
# Returns the number of centres `n`; `positions(k)`, the members of the k-th
# region; and `as_region(k, positions)`, which turns them into surface vertex
# indices carrying the attributes that the iterators document. With a
# `nodeset`, centres are visited in the order given and regions contain nodeset
# members only; geodesic paths may not leave the nodeset.
.searchlight_regions <- function(surfgeom, radius, nodeset, distance_type) {
  g <- graph(surfgeom)
  n <- igraph::vcount(g)
  weights <- .check_radius_search(radius, igraph::E(g)$dist)
  edges <- .edge_matrix(g)
  cds <- coords(surfgeom)
  # The sphere comes from the whole surface: a nodeset may be a small patch.
  sphere <- if (distance_type == "spherical") .sphere_params(cds)

  if (is.null(nodeset)) {
    nodeset <- seq_len(n)
  } else {
    nodeset <- .coerce_surface_indices(nodeset, field = "'nodeset'")
    if (any(nodeset < 1L) || any(nodeset > n)) {
      stop("'nodeset' contains indices outside the surface")
    }
    if (anyDuplicated(nodeset)) {
      stop("'nodeset' must not contain duplicates")
    }
    # Renumber vertices by position in the nodeset, dropping all others.
    edges <- matrix(match(edges, nodeset), ncol = 2L)
    keep <- !is.na(edges[, 1L]) & !is.na(edges[, 2L])
    edges <- edges[keep, , drop = FALSE]
    weights <- weights[keep]
    cds <- cds[nodeset, , drop = FALSE]
  }

  nb <- .radius_neighbors(cds, edges, weights, radius, seq_along(nodeset),
                          distance_type, sphere, keep_distance = FALSE)
  offset <- nb$offset
  members <- nb$j

  list(
    n = length(nodeset),
    # Positions of the members of region k within the nodeset.
    positions = function(k) members[seq.int(offset[k] + 1, offset[k + 1])],
    as_region = function(k, positions) {
      region <- nodeset[positions]
      attr(region, "center") <- nodeset[k]
      attr(region, "center.index") <- nodeset[k]
      attr(region, "length") <- length(region)
      region
    }
  )
}

.searchlight_deflist <- function(regions, order) {
  fun <- function(n) {
    if (n < 1 || n > length(order)) stop("Index out of bounds")
    k <- order[n]
    regions$as_region(k, regions$positions(k))
  }
  deflist::deflist(fun, len = length(order))
}

#' Create a Random Searchlight iterator for surface mesh
#'
#' @description
#' Creates an iterator that randomly samples searchlight regions on a surface mesh
#' using the selected distance metric (geodesic by default) to define regions.
#'
#' @param surfgeom A \code{\linkS4class{SurfaceGeometry}} object representing the surface mesh.
#' @param radius Numeric, radius of the searchlight in mm, measured with the
#'   metric selected by \code{distance_type} (geodesic by default).
#'   Must be a positive numeric scalar.
#' @param nodeset Integer vector, optional subset of surface node indices to use.
#'   If supplied, must contain more than one index, without duplicates.
#' @param as_deflist Logical, whether to return a deflist object.
#' @param distance_type Character, the distance metric to use: \code{"geodesic"}
#'   (the default), \code{"euclidean"}, or \code{"spherical"}. The default is
#'   retained for compatibility and differs from \code{\link{SurfaceSearchlight}()},
#'   which defaults to Euclidean distance.
#'
#' @return An iterator object of class "RandomSurfaceSearchlight".
#'
#' @details
#' On each call to \code{nextElem}, a set of surface nodes is returned.
#' These nodes are vertex indices of \code{surfgeom}, starting with the center.
#' The center is also stored in the attributes \code{"center"} and
#' \code{"center.index"}. If \code{nodeset} is supplied, only its members are
#' used, and geodesic paths may not leave it.
#' When \code{as_deflist=TRUE}, the random ordering of centers is fixed when the
#' object is created. Use \code{set.seed} before construction for reproducible
#' sequences.
#'
#' Pass \code{distance_type} explicitly to both searchlight constructors when
#' comparing systematic and random sampling. Geodesic distance follows shortest
#' paths along mesh edges; Euclidean distance can include nearby vertices on
#' opposite sides of a fold. Use spherical distance only for a spherical surface.
#'
#' @examples
#' \donttest{
#' file <- system.file("extdata", "std.8_lh.smoothwm.asc", package = "neurosurf")
#' geom <- read_surf(file)
#' searchlight <- RandomSurfaceSearchlight(geom, 12)
#' set.seed(42)
#' dl <- RandomSurfaceSearchlight(geom, 12, as_deflist=TRUE)
#' attr(dl[[1]], "center")
#' nodes <- searchlight$nextElem()
#' length(nodes) > 1
#' }
#' # Match the distance metric across both sampling strategies.
#' geom <- example_surface_geometry()
#' standard <- SurfaceSearchlight(geom, 1.5, distance_type = "euclidean")
#' set.seed(42)
#' random <- RandomSurfaceSearchlight(geom, 1.5, distance_type = "euclidean")
#' random$nextElem()
#'
#' @importFrom deflist deflist
#' @export
RandomSurfaceSearchlight <- function(
    surfgeom, radius=8, nodeset=NULL, as_deflist=FALSE,
    distance_type=c("geodesic", "euclidean", "spherical")) {
  distance_type <- match.arg(distance_type)
  assertthat::assert_that(is.numeric(radius), radius > 0, length(radius) == 1)
  if (!is.null(nodeset)) assertthat::assert_that(length(nodeset) > 1)
  assertthat::assert_that(length(radius) == 1, radius > 0)
  regions <- .searchlight_regions(surfgeom, radius, nodeset, distance_type)

  if (as_deflist) {
    return(.searchlight_deflist(regions, sample.int(regions$n)))
  }

  done <- logical(regions$n)
  prog <- function() { sum(done)/length(done) }

  nextEl <- function() {
    if (!all(done)) {
      ## sample from remaining nodes
      center <- .resample(which(!done), 1)
      members <- regions$positions(center)
      members <- members[!done[members]]
      done[members] <<- TRUE
      regions$as_region(center, members)
    } else {
      stop('StopIteration')
    }
  }

  obj <- list(nextElem=nextEl, progress=prog)
  class(obj) <- c("RandomSurfaceSearchlight", 'abstractiter', 'iter')
  obj

}


#' SurfaceSearchlight
#'
#' Create a systematic Searchlight iterator for a surface mesh.
#'
#' @description
#' Creates an iterator that systematically samples searchlight regions on a surface mesh.
#' Regions are defined by \code{distance_type}, which defaults to Euclidean
#' distance between vertex coordinates; pass \code{distance_type = "geodesic"}
#' for distance along the mesh.
#'
#' @param surfgeom A \code{\linkS4class{SurfaceGeometry}} object representing the surface mesh.
#' @param radius Numeric, radius of the searchlight in mm, measured with the
#'   metric selected by \code{distance_type} (Euclidean by default).
#'   Must be a positive, length-one value.
#' @param nodeset Integer vector, optional subset of surface node indices to use.
#'   If provided, it must contain more than one index, without duplicates.
#' @param distance_type Character, the distance metric to use: \code{"euclidean"}
#'   (the default), \code{"geodesic"}, or \code{"spherical"}. Note that the default
#'   differs from \code{\link{neighbor_graph}()} and
#'   \code{\link{RandomSurfaceSearchlight}()}, which use geodesic distance.
#' @param as_deflist Logical, whether to return a deflist object.
#'
#' @return An iterator object of class "Searchlight".
#'
#' @details
#' This function creates a systematic searchlight iterator, which visits each node
#' of the surface mesh in order, or the members of \code{nodeset} in the order
#' given. If \code{nodeset} is supplied, searchlights contain only its members,
#' and geodesic paths may not leave it. The searchlight region for each node is defined
#' by the specified radius and distance metric.
#' The Euclidean default is retained for compatibility with existing analyses.
#' Pass \code{distance_type} explicitly to this function and
#' \code{\link{RandomSurfaceSearchlight}()} to use the same metric for both
#' sampling strategies. Geodesic distance follows shortest paths along mesh
#' edges; Euclidean distance can include nearby vertices on opposite sides of
#' a fold. Use spherical distance only for a spherical surface.
#'
#' @examples
#' \donttest{
#' file <- system.file("extdata", "std.8_lh.smoothwm.asc", package = "neurosurf")
#' geom <- read_surf(file)
#' searchlight <- SurfaceSearchlight(geom, 12, distance_type = "geodesic")
#' nodes <- searchlight$nextElem()
#' }
#'
#' @export
SurfaceSearchlight <- function(surfgeom, radius=8, nodeset=NULL, distance_type=c("euclidean", "geodesic", "spherical"), as_deflist=FALSE) {
  distance_type <- match.arg(distance_type)
  assertthat::assert_that(is.numeric(radius), length(radius) == 1, radius > 0)
  if (!is.null(nodeset)) assertthat::assert_that(length(nodeset) > 1)

  regions <- .searchlight_regions(surfgeom, radius, nodeset, distance_type)

  if (as_deflist) {
    return(.searchlight_deflist(regions, seq_len(regions$n)))
  }

  index <- 0
  prog <- function() { index/regions$n }
  getIndex <- function() { index }

  nextEl <- function() {
    if (index < regions$n) {
      index <<- index + 1
      regions$as_region(index, regions$positions(index))
    } else {
      stop('StopIteration')
    }
  }

  obj <- list(nextElem=nextEl, progress=prog, index=getIndex)
  class(obj) <- c("Searchlight", 'abstractiter', 'iter')
  obj

}

#' Print Method for Searchlight Iterator
#'
#' @param x An object of class "Searchlight"
#' @param ... Additional arguments (not used)
#' @return Invisibly returns the Searchlight object (called for side effect).
#' @method print Searchlight
#' @export
#' @importFrom crayon bold blue green red yellow style silver bgBlue white
print.Searchlight <- function(x, ...) {
  # Check if crayon is available
  has_crayon <- requireNamespace("crayon", quietly = TRUE)

  # Define styling functions
  header <- if(has_crayon) function(txt) crayon::bgBlue(crayon::white(crayon::bold(txt))) else function(txt) txt
  title <- if(has_crayon) function(txt) crayon::blue(crayon::bold(txt)) else function(txt) txt
  subtitle <- if(has_crayon) function(txt) crayon::green(txt) else function(txt) txt
  highlight <- if(has_crayon) function(txt) crayon::yellow(txt) else function(txt) txt
  normal <- if(has_crayon) function(txt) crayon::silver(txt) else function(txt) txt

  # Get available info
  progress_val <- tryCatch(x$progress(), error = function(e) NA)
  current_index <- tryCatch(x$index(), error = function(e) NA) # Renamed from getIndex for clarity if needed

  cat("\n")
  cat(header(" Surface Searchlight Iterator "), "\n\n")

  cat(title("  Iterator Status:"), "\n")
  if (!is.na(progress_val)) {
      # Attempt to get total number of steps if possible (might require modification)
      # total_nodes <- tryCatch(x$getTotal(), error = function(e) NA) # Hypothetical function
      # if (!is.na(total_nodes) && !is.na(current_index)) {
      #    cat("  ", subtitle("Current Step:"), "", highlight(format(current_index, big.mark=",")), " / ", highlight(format(total_nodes, big.mark=",")), "\n", sep="")
      # } else {
      #    cat("  ", subtitle("Current Step:"), "", highlight(format(current_index, big.mark=",")), " (Total unknown)", "\n", sep="")
      # }
      cat("  ", subtitle("Progress:"), "   ", highlight(paste0(round(progress_val * 100, 1), "%")), "\n", sep="")
  } else {
      cat("  ", normal("(Progress information not available)"), "\n")
  }
  cat("\n")
  cat(normal("  (Note: Radius, distance type, and geometry details are not shown in this view)"), "\n")
  cat("\n")

  invisible(x)
}
