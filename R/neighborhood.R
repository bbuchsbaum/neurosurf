#' @include all_class.R
#' @include all_generic.R
NULL

# Shared validation for radius searches; returns the weights as doubles.
.check_radius_search <- function(radius, edgeWeights) {
  assertthat::assert_that(is.numeric(edgeWeights),
                          msg="edgeWeights must be numeric")
  assertthat::assert_that(!any(is.na(edgeWeights)),
                          msg="edgeWeights cannot contain NA values")
  assertthat::assert_that(is.numeric(radius), length(radius) == 1,
                          !is.na(radius), radius > 0,
                          msg="radius must be a single positive number")
  as.numeric(edgeWeights)
}

# Centre and radius of the sphere through `cds`. Coordinates already centred on
# the origin (the FreeSurfer convention) are used as they are; otherwise the
# sphere is fitted by least squares.
.sphere_params <- function(cds) {
  r <- sqrt(rowSums(cds^2))
  origin <- list(center = c(0, 0, 0), radius = mean(r))
  if (diff(range(r)) > 0.01 * mean(r)) {
    # |v|^2 = 2 c.v + (R^2 - |c|^2) is linear in the centre c.
    fit <- stats::lm.fit(cbind(2 * cds, 1), rowSums(cds^2))
    if (fit$rank == 4L) {
      center <- unname(fit$coefficients[1:3])
      residual <- sqrt(rowSums(sweep(cds, 2, center)^2))
      if (diff(range(residual)) <= 0.01 * mean(residual)) {
        return(list(center = center, radius = mean(residual)))
      }
    }
  }
  if (origin$radius <= 0) {
    stop("spherical distance requested but radius cannot be computed (degenerate coords)")
  }
  origin
}

# Neighbours of `sources` within `radius`, as compressed lists: the neighbours
# of source s are j[(offset[s] + 1):offset[s + 1]], the source itself first and
# then in order of increasing distance `d`.
#
# `edges` is a two-column matrix of 1-based endpoints, used with `weights` for
# geodesic distance only; `cds` is used for the other metrics.
.radius_neighbors <- function(cds, edges, weights, radius, sources,
                              distance_type, sphere = NULL,
                              keep_distance = TRUE) {
  sources <- as.integer(sources)
  if (distance_type == "geodesic") {
    if (any(weights < 0)) {
      stop("edgeWeights must be non-negative")
    }
    return(geodesic_radius_cpp(nrow(cds), edges[, 1], edges[, 2],
                               weights, sources, radius, keep_distance))
  }
  if (distance_type == "euclidean") {
    return(euclidean_radius_cpp(cds, sources, radius, keep_distance))
  }

  # Great-circle distance is monotone in the chord between unit vectors.
  if (is.null(sphere)) sphere <- .sphere_params(cds)
  unit <- sweep(cds, 2, sphere$center)
  len <- sqrt(rowSums(unit^2))
  unit <- unit / ifelse(len > 0, len, 1)
  angle <- radius / sphere$radius
  chord <- if (angle > pi) 3 else 2 * sin(angle / 2)
  res <- euclidean_radius_cpp(unit, sources, chord, keep_distance)
  if (keep_distance) {
    res$d <- 2 * sphere$radius * asin(pmin(res$d / 2, 1))
  }
  res
}

# Two-column matrix of 1-based edge endpoints, in edge-id order.
.edge_matrix <- function(g) {
  e <- igraph::as_edgelist(g, names = FALSE)
  storage.mode(e) <- "integer"
  e
}

#' Find Neighboring Nodes Within a Specified Radius
#'
#' @description
#' Internal function that identifies all nodes within a specified radius from a given node in a graph.
#'
#' @param graph An igraph object representing the mesh connectivity
#' @param node Integer; the index of the node for which to find neighbors
#' @param radius Numeric; the maximum distance within which to consider nodes as neighbors
#' @param edgeWeights Numeric vector; weights for edges used in distance computation
#' @param max_order Integer; optional limit on the number of edges between
#'   \code{node} and a neighbor. If NULL, only \code{radius} limits the search.
#' @importFrom assertthat assert_that
#'
#' @return Integer vector of node indices that are within the specified radius
#'   of the input node, nearest first, excluding the node itself
#'
#' @noRd
findNeighbors <- function(graph, node, radius, edgeWeights, max_order=NULL) {
  edgeWeights <- .check_radius_search(radius, edgeWeights)
  assertthat::assert_that(is.numeric(node), length(node) == 1,
                          node %% 1 == 0,
                          msg="node must be a single integer index")
  assertthat::assert_that(node >= 1, node <= igraph::vcount(graph),
                          msg="node index out of range")

  edges <- .edge_matrix(graph)
  found <- geodesic_radius_cpp(igraph::vcount(graph), edges[, 1], edges[, 2],
                               edgeWeights, as.integer(node), radius,
                               FALSE)$j[-1]
  if (!is.null(max_order)) {
    reach <- igraph::ego(graph, order = max_order, nodes = node)[[1]]
    found <- found[found %in% as.integer(reach)]
  }
  found
}

#' Find Node Neighbors in a Surface Mesh
#'
#' @description
#' Identifies all neighboring nodes within a specified radius for a given surface mesh.
#'
#' @param surf A SurfaceGeometry object or igraph object representing the mesh
#' @param radius Numeric; the spatial radius within which to search for neighbors. Must be positive.
#' @param edgeWeights Numeric vector; weights for edges used in distance computation. Length must equal the number of edges.
#' @param nodes Integer vector; subset of nodes to find neighbors for. If NULL, uses all nodes
#' @param distance_type Character; type of distance metric to use: "euclidean", "geodesic", or "spherical"
#'
#' @return A list of matrices, each containing neighbor information:
#'   \item{i}{Source node index}
#'   \item{j}{Neighbor node index}
#'   \item{d}{Distance between nodes}
#'
#' @details
#' The function supports three distance metrics: Euclidean, geodesic, and spherical.
#' Every node closer than \code{radius} is returned: the node itself first, then
#' its neighbors in order of increasing distance. The cost depends on the number
#' of \code{nodes} requested and the size of their neighborhoods, not on the size
#' of the mesh. \code{edgeWeights} are used by the geodesic metric only and must
#' be non-negative.
#'
#' For spherical distances, the surface is assumed to be a sphere. Its center is
#' taken to be the origin, or is estimated from the vertices if they are not
#' centered there.
#'
#' @importFrom igraph V distances
#' @importFrom assertthat assert_that
#'
#' @examples
#' # Load a sample inflated surface from the package
#' surf_file <- system.file("extdata", "std.8_lh.inflated.asc", package = "neurosurf")
#' surf <- read_surf_geometry(surf_file)
#'
#' # Create edge weights (using uniform weights for simplicity)
#' g <- graph(surf)
#' edge_weights <- rep(1, length(igraph::E(g)))
#'
#' # Find neighbors within a 10mm radius for the first 5 vertices
#' neighbors <- find_all_neighbors(surf, radius = 10,
#'                                edgeWeights = edge_weights,
#'                                nodes = 1:5,
#'                                distance_type = "geodesic")
#'
#' # Check the number of neighbors found for the first vertex
#' nrow(neighbors[[1]])
#'
#' # Look at the first few neighbors of the first vertex
#' head(neighbors[[1]])
#'
#' @export
find_all_neighbors <- function(surf, radius, edgeWeights, nodes=NULL,
                               distance_type=c("euclidean", "geodesic", "spherical")) {
  if (inherits(surf, "igraph")) {
    g <- surf
  } else {
    g <- graph(surf)
  }

  if (igraph::vcount(g) < 2) {
    return(lapply(nodes %||% igraph::V(g), function(v) matrix(0, 0, 0)))
  }

  res <- .graph_neighbors(g, radius, edgeWeights, nodes, match.arg(distance_type))
  neighbor_matrices_cpp(res$sources, res$offset, res$j, res$d)
}

# Validated neighbour search on a mesh graph, as compressed lists plus the
# `sources` they belong to.
.graph_neighbors <- function(g, radius, edgeWeights, nodes, distance_type) {
  edgeWeights <- .check_radius_search(radius, edgeWeights)
  if (!is.null(nodes)) {
    assertthat::assert_that(is.numeric(nodes),
                            msg="nodes must be numeric indices")
    assertthat::assert_that(!any(is.na(nodes)),
                            msg="nodes cannot contain NA values")
    assertthat::assert_that(all(nodes %% 1 == 0),
                            msg="nodes must be integer indices")
    assertthat::assert_that(all(nodes >= 1), all(nodes <= igraph::vcount(g)),
                            msg="nodes indices out of range")
  }
  if (length(edgeWeights) != igraph::ecount(g)) {
    stop("edgeWeights must be a numeric vector with one value per edge")
  }
  if (length(edgeWeights) > 0 && all(edgeWeights <= 0)) {
    stop("edgeWeights must contain positive values")
  }

  sources <- as.integer(nodes %||% seq_len(igraph::vcount(g)))
  # Geodesic distance needs only the edges, not the coordinates.
  cds <- if (distance_type == "geodesic") {
    matrix(0, igraph::vcount(g), 0L)
  } else {
    coords(g)
  }
  res <- .radius_neighbors(cds, .edge_matrix(g), edgeWeights, radius,
                           sources, distance_type)
  res$sources <- sources
  res
}

# Directed 'igraph' with an edge from every source to each of its neighbours
# (itself included). It has the same vertices as the mesh graph `g`.
.neighbor_igraph <- function(g, radius, edgeWeights, nodes, distance_type) {
  res <- .graph_neighbors(g, radius, edgeWeights, nodes, distance_type)
  from <- rep(res$sources, diff(res$offset))
  ng <- igraph::make_graph(rbind(from, res$j), n = igraph::vcount(g),
                           directed = TRUE)
  igraph::set_edge_attr(ng, "dist", value = res$d)
}


#' @param distance_type the type of distance metric to use
#' @details
#' The result has the same vertices as the surface mesh. Each requested node has
#' a directed edge to every node within \code{radius}, itself included, with the
#' distance stored in the \code{dist} edge attribute.
#' @examples
#' \donttest{
#' # Build a neighbor graph from a simple SurfaceGeometry
#' geom <- example_surface_geometry()
#' g_geom <- neighbor_graph(geom, radius = 1)
#' igraph::vcount(g_geom)
#' }
#' @importFrom igraph E
#' @export
#' @rdname neighbor_graph-methods
setMethod(f="neighbor_graph", signature=c(x="igraph", radius="numeric", edgeWeights="missing", nodes="missing"),
          def=function(x, radius, edgeWeights=NULL, nodes=NULL,
                      distance_type=c("geodesic", "euclidean", "spherical")) {
            distance_type <- match.arg(distance_type)
            # Use default edge weights if missing
            if (is.null(edgeWeights)) {
              edgeWeights=igraph::E(x)$dist
            }
            .neighbor_igraph(x, radius, as.vector(edgeWeights), NULL, distance_type)
          })




#' @rdname neighbor_graph-methods
#' @export
setMethod(f="neighbor_graph", signature=c(x="SurfaceGeometry", radius="numeric", edgeWeights="missing", nodes="missing"),
          def=function(x, radius, edgeWeights=NULL, nodes=NULL, distance_type=c("geodesic", "euclidean", "spherical")) {
            distance_type <- match.arg(distance_type)
            # Use default edge weights if missing
            if (is.null(edgeWeights)) {
              edgeWeights=igraph::E(graph(x))$dist
            }
            .neighbor_igraph(graph(x), radius, as.vector(edgeWeights), NULL, distance_type)
          })



#' @rdname neighbor_graph-methods
#' @export
setMethod(f="neighbor_graph", signature=c(x="SurfaceGeometry", radius="numeric", edgeWeights="numeric", nodes="missing"),
          def=function(x, radius, edgeWeights, distance_type=c("geodesic", "euclidean", "spherical")) {
            distance_type <- match.arg(distance_type)
            stopifnot(length(edgeWeights) == length(igraph::E(graph(x))))
            .neighbor_igraph(graph(x), radius, edgeWeights, NULL, distance_type)
          })



#' @rdname neighbor_graph-methods
#' @export
setMethod(f="neighbor_graph", signature=c(x="SurfaceGeometry", radius="numeric", edgeWeights="numeric", nodes="numeric"),

          def=function(x,radius, edgeWeights, nodes, distance_type=c("geodesic", "euclidean", "spherical")) {
            distance_type <- match.arg(distance_type)
            assert_that(length(edgeWeights) == length(igraph::E(graph(x))))
            .neighbor_igraph(graph(x), radius, edgeWeights, nodes, distance_type)
          })

#' @rdname neighbor_graph-methods
#' @export
setMethod(f="neighbor_graph", signature=c(x="SurfaceGeometry", radius="numeric", edgeWeights="missing", nodes="numeric"),
          def=function(x,radius, nodes, distance_type=c("geodesic", "euclidean", "spherical")) {
            distance_type <- match.arg(distance_type)
            .neighbor_igraph(graph(x), radius, igraph::E(graph(x))$dist, nodes, distance_type)
          })



# L = D - A, or I - D^-1/2 A D^-1/2 when normalized. Isolated vertices have
# zero rows in both.
.surface_laplacian <- function(x, normalized = FALSE, weights = NULL) {
  if (!is.logical(normalized) || length(normalized) != 1L || is.na(normalized)) {
    stop("'normalized' must be TRUE or FALSE")
  }
  g <- graph(x)
  edges <- .edge_matrix(g)
  if (is.null(weights)) {
    weights <- rep(1, nrow(edges))
  } else if (length(weights) != nrow(edges) || anyNA(weights)) {
    stop("'weights' must have one non-missing value per edge")
  }
  n <- igraph::vcount(g)
  adj <- Matrix::sparseMatrix(i = c(edges[, 1], edges[, 2]),
                              j = c(edges[, 2], edges[, 1]),
                              x = c(weights, weights), dims = c(n, n))
  degree <- Matrix::rowSums(adj)
  if (!normalized) {
    lap <- Matrix::Diagonal(x = degree) - adj
  } else {
    if (any(degree < 0)) {
      stop("the normalized Laplacian needs non-negative weighted degrees")
    }
    connected <- degree > 0
    scale <- Matrix::Diagonal(x = ifelse(connected, 1 / sqrt(degree), 0))
    lap <- Matrix::Diagonal(x = as.numeric(connected)) -
      scale %*% adj %*% scale
  }
  methods::as(methods::as(lap, "generalMatrix"), "CsparseMatrix")
}

#' @details
#' For a \code{SurfaceGeometry}, the Laplacian is \eqn{L = D - A}, where \eqn{A}
#' is the (weighted) adjacency matrix of the mesh and \eqn{D} its diagonal matrix
#' of row sums. Edges have weight 1 unless \code{weights} supplies one value per
#' edge, in the order of \code{igraph::E(graph(x))}. With
#' \code{normalized = TRUE} the result is the symmetric normalized Laplacian
#' \eqn{I - D^{-1/2} A D^{-1/2}}. \code{normalized} defaults to \code{FALSE}.
#' @examples
#' geom <- example_surface_geometry()
#' laplacian(geom)
#' laplacian(geom, normalized = TRUE)
#' @export
#' @rdname laplacian-methods
setMethod(f="laplacian", signature=c(x="SurfaceGeometry", normalized="missing", weights="missing"),
          def=function(x) {
            .surface_laplacian(x)
          })

#' @export
#' @rdname laplacian-methods
setMethod(f="laplacian", signature=c(x="SurfaceGeometry", normalized="missing", weights="numeric"),
          def=function(x, weights) {
            .surface_laplacian(x, weights = weights)
          })

#' @export
#' @rdname laplacian-methods
setMethod(f="laplacian", signature=c(x="SurfaceGeometry", normalized="logical", weights="missing"),
          def=function(x, normalized) {
            .surface_laplacian(x, normalized)
          })

#' @export
#' @rdname laplacian-methods
setMethod(f="laplacian", signature=c(x="SurfaceGeometry", normalized="logical", weights="numeric"),
          def=function(x, normalized, weights) {
            .surface_laplacian(x, normalized, weights)
          })

#' @export
#' @rdname adjacency-methods
setMethod(f="adjacency", signature=c(x="SurfaceGeometry", attr="numeric"),
          def=function(x, attr) {
            g <- graph(x)
            igraph::E(g)$awt <- attr
            igraph::as_adjacency_matrix(g, attr="awt")
          })


#' @export
#' @rdname adjacency-methods
setMethod(f="adjacency", signature=c(x="SurfaceGeometry", attr="character"),
          def=function(x, attr) {
            igraph::as_adjacency_matrix(graph(x), attr=attr)
          })


#' @export
#' @rdname adjacency-methods
setMethod(f="adjacency", signature=c(x="SurfaceGeometry", attr="missing"),
          def=function(x) {
            igraph::as_adjacency_matrix(graph(x))
          })


#' Smooth a Brain Surface Geometry
#'
#' This method applies smoothing to a brain surface geometry object of class \code{SurfaceGeometry} using various algorithms. Smoothing is useful for removing noise and creating a more continuous surface.
#'
#' @param x A \code{\linkS4class{SurfaceGeometry}} object representing the brain surface to be smoothed.
#' @param type A character string specifying the smoothing algorithm to use. Available options are:
#' \describe{
#'   \item{"taubin"}{Applies Taubin smoothing, which preserves the overall shape of the surface while reducing noise.}
#'   \item{"laplace"}{Performs Laplacian smoothing, which is a basic smoothing method that averages the position of each vertex with its neighbors.}
#'   \item{"HClaplace"}{Applies a Laplacian smoothing with hard constraints. It preserves the boundary vertices and is useful for surfaces with important edge features.}
#'   \item{"fujiLaplace"}{Uses a Laplacian smoothing method that preserves features more aggressively than the basic Laplacian method.}
#'   \item{"angWeight"}{Performs angle-weighted smoothing, which considers the angles between faces to preserve sharp features.}
#'   \item{"surfPreserveLaplace"}{Applies surface-preserving Laplacian smoothing, aiming to maintain the original surface's key characteristics while smoothing.}
#' }
#' @param lambda A numeric value that controls the amount of smoothing. Higher values lead to more aggressive smoothing. This parameter is particularly relevant for Taubin and Laplacian smoothing methods.
#' @param mu A numeric value used in Taubin smoothing to control shrinkage. A value close to zero reduces shrinkage, while a negative value can help in shape preservation.
#' @param delta A numeric value used in certain smoothing algorithms to adjust the influence of smoothing (e.g., in surface-preserving methods).
#' @param iteration An integer specifying the number of smoothing iterations to apply. More iterations result in a smoother surface but can also lead to excessive flattening.
#'
#' @return The function returns the smoothed \code{SurfaceGeometry} object with the updated mesh and matching edge lengths.
#'
#' @examples
#' # Load a surface file from the extdata directory
#' surf_file <- system.file("extdata", "std.8_lh.inflated.asc", package = "neurosurf")
#' surface <- read_surf_geometry(surf_file)
#'
#' # Apply Taubin smoothing to the brain surface
#' smoothed_surface1 <- smooth(surface, type = "taubin", lambda = 0.5, mu = -0.5, iteration = 10)
#'
#' # Apply surface-preserving Laplacian smoothing
#' smoothed_surface2 <- smooth(surface, type = "surfPreserveLaplace", iteration = 5)
#'
#' @importFrom Rvcg vcgSmooth
#' @seealso \code{\link[Rvcg]{vcgSmooth}} for more details on the underlying smoothing algorithms.
#' @export
#' @rdname smooth-methods
setMethod(f="smooth", signature=c(x="SurfaceGeometry"),
          def=function(x, type=c("taubin","laplace","HClaplace","fujiLaplace","angWeight","surfPreserveLaplace"),
                       lambda=.7, mu=-.53, delta=.1, iteration=5) {
            smesh <- Rvcg::vcgSmooth(x@mesh, type=type, lambda=lambda, mu=mu, delta=delta, iteration=iteration)
            x@mesh <- smesh
            # Geodesic distances and data smoothing read the graph, so its
            # coordinates and edge lengths have to follow the mesh.
            x@graph <- meshToGraph(t(smesh$vb[1:3, , drop = FALSE]),
                                   t(smesh$it) - 1)
            x
          })

#' Smooth Data on a NeuroSurface Object
#'
#' This method applies smoothing to the data values associated with a \code{\linkS4class{NeuroSurface}} object. Unlike the geometric smoothing applied to \code{\linkS4class{SurfaceGeometry}}, this function smooths the scalar values (e.g., intensity or activation) associated with each vertex on the surface.
#'
#' @param x A \code{\linkS4class{NeuroSurface}} object containing the brain surface and associated data to be smoothed.
#' @param sigma A numeric value specifying the smoothing radius. This defines the neighborhood around each vertex used to compute the smoothed value. Default is 5.
#' @param ... Additional arguments passed to the smoothing function.
#'
#' @return A new \code{NeuroSurface} object with the smoothed data values. The geometry remains unchanged.
#'
#' @details
#' The smoothing process involves averaging the data values within a geodesic
#' neighbourhood of each vertex.  For every vertex the function uses
#' the same search as \code{\link{find_all_neighbors}} to locate all vertices within the radius
#' specified by \code{sigma}.  The smoothed value is the mean of the vertex's own
#' value and those of its neighbours.  If \code{x} has data for only some of the
#' surface vertices, the average is over the neighbours that have data.  A
#' missing value at any of them gives a missing result.  Increasing \code{sigma} results in
#' broader smoothing because more neighbours are included in the average.
#'
#' The smoothing is particularly useful when working with noisy data or when a smoother representation of the underlying signal is desired. It is commonly applied in neuroimaging to enhance visualization or prepare data for further analysis.
#'
#' @examples
#' # Create a tiny example surface and data
#' surface <- example_surface_geometry()
#' n_vertices <- nrow(coords(surface))
#' random_data <- rnorm(n_vertices)
#'
#' neuro_surf <- NeuroSurface(geometry = surface,
#'                           indices = seq_len(n_vertices),
#'                           data = random_data)
#'
#' # Apply smoothing with different radii
#' smoothed_small <- smooth(neuro_surf, sigma = 1)
#' smoothed_large <- smooth(neuro_surf, sigma = 2)
#'
#' # The original geometry is preserved, but the data is smoothed
#' head(series(smoothed_large, indices(smoothed_large)))
#'
#' @seealso \code{\link{smooth,SurfaceGeometry-method}} for smoothing the geometry of a surface.
#' @export
setMethod(f="smooth", signature = c(x = "NeuroSurface"),
          def = function(x, sigma = 5, ...) {

            ind <- x@indices
            g <- graph(x)
            weights <- .check_radius_search(sigma, igraph::E(g)$dist)
            edges <- .edge_matrix(g)

            # Data are stored in the order of `indices`, which may be a subset
            # or a permutation of the vertices.
            n <- igraph::vcount(g)
            values <- numeric(n)
            values[ind] <- as.numeric(x@data)
            present <- logical(n)
            present[ind] <- TRUE

            svals <- geodesic_mean_cpp(n, edges[, 1], edges[, 2], weights,
                                       ind, sigma, values, present)
            NeuroSurface(x@geometry, indices = ind, data = svals)
          })



#' Project 3D Coordinates onto a Surface and Smooth the Values
#'
#' This function projects a set of 3D coordinates onto a given surface and creates a \code{\linkS4class{NeuroSurface}} object with the smoothed values.
#' The projection is performed by finding the closest points on the surface, and then a kernel density smoother is applied locally to produce the final values.
#'
#' @param surfgeom A \code{\linkS4class{SurfaceGeometry}} object representing the surface onto which the coordinates will be projected.
#' @param points A numeric matrix with three columns (x, y, z) representing the 3D
#'   coordinates to be projected onto the surface.
#' @param sigma A numeric value specifying the smoothing radius for the kernel density smoother. Default is 5.
#' @param ... Additional arguments passed to the smoothing function.
#'
#' @return A \code{\linkS4class{NeuroSurface}} object with the smoothed values mapped onto the surface.
#'
#' @details
#' The function first projects each 3D coordinate onto the closest point on the surface defined by \code{surfgeom}.
#' The values at these projected points are then smoothed using a kernel density smoother, where the \code{sigma} parameter controls the extent of the smoothing.
#' The result is a \code{NeuroSurface} object containing the smoothed values, suitable for further analysis or visualization.
#'
#' @examples
#' # Load a sample surface from the package
#' surf_file <- system.file("extdata", "std.8_lh.inflated.asc", package = "neurosurf")
#' surfgeom <- read_surf_geometry(surf_file)
#'
#' # Get the surface coordinates
#' surf_coords <- coords(surfgeom)
#'
#' # Create some sample 3D coordinates to project
#' # We'll use a subset of the surface vertices with small random offsets
#' set.seed(123)
#' sample_indices <- sample(1:nrow(surf_coords), 50)
#' sample_coords <- surf_coords[sample_indices, ] + matrix(rnorm(150, 0, 0.5), ncol = 3)
#'
#' # Project these coordinates onto the surface
#' projected_surface <- projectCoordinates(surfgeom, sample_coords, sigma = 3)
#'
#' # Check the result
#' vals <- series(projected_surface, indices(projected_surface))
#' max(vals)        # Maximum density value
#' sum(vals > 0)    # Number of vertices with non-zero values
#'
#' @export
projectCoordinates <- function(surfgeom, points, sigma=5, ...) {
  # Input validation
  if (!inherits(surfgeom, "SurfaceGeometry")) {
    stop("surfgeom must be a SurfaceGeometry object")
  }

  if (!is.matrix(points)) {
    stop("points must be a matrix")
  }

  if (ncol(points) != 3) {
    stop("points must have exactly 3 columns (x, y, z)")
  }

  if (!is.numeric(sigma) || sigma <= 0) {
    stop("sigma must be a positive number")
  }

  # Get the surface vertices
  surf_coords <- coords(surfgeom)

  # Check if we have any vertices
  if (nrow(surf_coords) == 0) {
    stop("Surface has no vertices")
  }

  # Find the closest vertex on the surface for each coordinate using FNN
  tryCatch({
    nearest_vertices <- FNN::get.knnx(surf_coords, points, k=1)$nn.index[,1]
  }, error = function(e) {
    stop("Error finding nearest vertices: ", e$message)
  })

  # Create initial data vector for the NeuroSurface with counts of nearest points
  n_vertices <- nrow(surf_coords)
  data_vec <- numeric(n_vertices)

  # Count occurrences of each vertex
  tabulated_vertices <- table(nearest_vertices)
  vertex_indices <- as.numeric(names(tabulated_vertices))

  # Validate indices before assignment
  if (any(vertex_indices > n_vertices) || any(vertex_indices < 1)) {
    stop("Invalid vertex indices found")
  }

  # Assign counts to data vector
  data_vec[vertex_indices] <- as.numeric(tabulated_vertices)

  # Define valid surface node indices (all vertices)
  valid_indices <- 1:n_vertices

  # Create a NeuroSurface object with these values
  tryCatch({
    neuro_surface <- NeuroSurface(geometry = surfgeom,
                                 indices = valid_indices,
                                 data = data_vec)
  }, error = function(e) {
    stop("Error creating NeuroSurface object: ", e$message)
  })

  # Smooth the values on the NeuroSurface
  tryCatch({
    smooth_surface <- smooth(neuro_surface, sigma = sigma, ...)
  }, error = function(e) {
    stop("Error smoothing surface: ", e$message)
  })

  return(smooth_surface)
}
