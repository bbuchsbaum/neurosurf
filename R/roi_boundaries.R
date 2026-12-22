#' Find boundaries of ROIs on a surface mesh
#'
#' This function identifies boundaries between regions of interest (ROIs)
#' defined on a triangular surface mesh. It is a translation of the core
#' parts of Stuart Oldham's \code{findROIboundaries} MATLAB function, adapted
#' for use with neurosurf objects.
#'
#' Four boundary representations are currently supported:
#' \itemize{
#'   \item \code{"midpoint"} (default): returns crisp single-width contour
#'     segments that run \emph{between} differing labels, through the midpoints
#'     of the mesh edges that separate them. This is the recommended method for
#'     drawing clean ROI/atlas outlines: shared borders are drawn once (no
#'     double lines) and adjacent segments join into continuous contours.
#'   \item \code{"smooth"}: returns chained polylines from a constrained
#'     partition guided by smoothed memberships. Original vertex labels and
#'     mesh-edge parcel adjacency are preserved, including small parcels.
#'   \item \code{"faces"}: returns a logical vector indicating which faces lie
#'     on a boundary between ROIs.
#'   \item \code{"edge_vertices"}: returns boundary paths traced through mesh
#'     vertices, using every boundary edge once. Paths are closed loops except
#'     where a boundary dead-ends, at the rim of an open mesh or along a
#'     one-vertex-wide spur; those are open chains. Borders are traced along
#'     vertices on both sides of a boundary, which can read as a thicker double
#'     line on coarse meshes.
#' }
#'
#' @param vertices Numeric matrix of vertex coordinates (\eqn{n \times 3}).
#' @param faces Integer matrix of face indices (\eqn{m \times 3}, 1-based).
#' @param vertex_id Integer vector of ROI labels for each vertex (length \eqn{n}).
#'   Vertices labelled \code{NA} belong to no ROI: borders with them are found,
#'   but they have no boundary or component count of their own. A \code{"midpoint"}
#'   segment lying on the unlabelled side has \code{boundary_roi_id} \code{NA}.
#' @param boundary_method One of \code{"midpoint"}, \code{"faces"},
#'   \code{"edge_vertices"}, or \code{"smooth"}.
#' @param verbose Logical; if \code{TRUE}, print progress messages.
#' @param use_cpp Ignored. The separate R implementation has been removed; the
#'   argument is kept so that existing calls keep working.
#' @param boundary_smooth Non-negative integer membership-smoothing iterations
#'   for \code{"smooth"}. Zero reproduces midpoint segment geometry.
#' @param t_clamp For \code{"smooth"}, symmetric edge-fraction bounds
#'   \code{c(lo, 1-lo)}, with \code{0 < lo <= 1/3} and upper bound below 1.
#'   \code{lo} also bounds each junction barycentric coordinate. Cannot be NULL.
#'
#' @details The smooth mode uses distinct one-ring neighbours and a lazy mean
#'   with weight 0.5. It places crossings using nonnegative endpoint label
#'   margins, falling back to a midpoint when neither endpoint supports its
#'   original label. Three-label junctions are equal-score solutions projected
#'   onto the interior barycentric simplex; singular solutions use the centroid.
#'   This is a piecewise-linear, vertex-preserving partition, not exact
#'   extraction of the unconstrained membership argmax. It matches
#'   \code{prepare_surface_parcels(boundary_method = "smooth")} for the same
#'   geometry, effective labels, smoothing, and clamp.
#'
#'   Smooth labels must be nonnegative R-representable integers (0 denotes the
#'   medial wall in rendering). Open meshes and unused vertices are supported.
#'   Duplicate/zero-area faces, repeated face indices, and edges incident to
#'   more than two faces are rejected. A non-manifold vertex alone is allowed.
#'   Shared border nodes are keyed by topology, never rounded coordinates.
#'   Existing modes retain their original input and output contracts.
#'
#' @return A list with elements:
#' \describe{
#'   \item{\code{boundary}}{For \code{"faces"}: logical vector of length
#'     \code{nrow(faces)} indicating boundary faces.
#'     For \code{"midpoint"}: list of \eqn{2 \times 3} coordinate matrices, one
#'     per contour segment.
#'     For \code{"edge_vertices"}: list of coordinate matrices (\eqn{k \times 3}),
#'     one per boundary path. Closed loops repeat their first point.}
#'   \item{\code{boundary_roi_id}}{Integer vector giving the ROI id associated
#'     with each boundary path (empty for \code{"faces"}).}
#'   \item{\code{roi_components}}{Integer vector parallel to
#'     \code{sort(unique(vertex_id))}. For \code{"midpoint"}: the number of
#'     connected components of each ROI on the mesh. For \code{"edge_vertices"}:
#'     the number of boundary paths of each ROI.}
#'   \item{\code{boundary_verts}}{For \code{"edge_vertices"}: list of integer
#'     vectors giving the vertex ids used for each boundary path; \code{NULL}
#'     for \code{"faces"}.}
#'   \item{\code{closed}}{For \code{"edge_vertices"}: logical vector, \code{TRUE}
#'     for closed loops and \code{FALSE} for open chains.}
#' }
#' For \code{"smooth"}, \code{boundary} contains ordered polylines (closed
#' paths repeat their first point). Additional fields are \code{label_pair}
#' (two sorted labels per path), \code{closed}, \code{path_nodes}, a unique
#' \code{nodes} table, and \code{crossings}/\code{junctions} provenance tables.
#' Crossings store canonical vertex indices \code{i < j}, endpoint labels,
#' \code{node_id}, signed margins \code{d_i}/\code{d_j}, pre-clamp
#' \code{t_raw}, final \code{t}, and fallback/clamp flags. Junctions store
#' \code{face_id}, \code{node_id}, raw \code{w_raw1:w_raw3} and final
#' \code{w1:w3} barycentrics in input-face order, and fallback/projection flags.
#' \code{provenance} records the algorithm version, kernel, iterations, clamp,
#' score tolerance, and tie rule (smallest incident label). Legacy single-owner
#' \code{boundary_roi_id}, \code{roi_components}, and \code{boundary_verts}
#' are NULL in this mode. Empty results preserve field types and dimensions.
#'
#' @examples
#' \donttest{
#' # Simple cube mesh with two ROIs (bottom vs top)
#' vertices <- matrix(c(
#'   0,0,0, 1,0,0, 1,1,0, 0,1,0,
#'   0,0,1, 1,0,1, 1,1,1, 0,1,1
#' ), ncol = 3, byrow = TRUE)
#'
#' faces <- matrix(c(
#'   1,2,3, 1,3,4,
#'   5,6,7, 5,7,8,
#'   1,2,6, 1,6,5,
#'   3,4,8, 3,8,7,
#'   1,4,8, 1,8,5,
#'   2,3,7, 2,7,6
#' ), ncol = 3, byrow = TRUE)
#'
#' roi <- c(1,1,1,1, 2,2,2,2)
#'
#' b <- find_roi_boundaries(vertices, faces, roi, boundary_method = "edge_vertices")
#' str(b$boundary)
#' }
#'
#' @export
find_roi_boundaries <- function(vertices,
                                faces,
                                vertex_id,
                                boundary_method = c("midpoint", "faces",
                                                    "edge_vertices", "smooth"),
                                verbose = FALSE,
                                use_cpp = TRUE,
                                boundary_smooth = 3L,
                                t_clamp = c(0.1, 0.9)) {
  boundary_method <- match.arg(boundary_method)

  if (boundary_method == "smooth") {
    return(.ns_build_parcel_partition(vertices, faces, vertex_id,
                                      boundary_smooth, t_clamp)$boundaries)
  }

  vertices <- as.matrix(vertices)
  faces <- as.matrix(faces)
  vertex_id <- as.vector(vertex_id)

  if (ncol(vertices) != 3L) {
    stop("vertices must be an n x 3 numeric matrix.")
  }
  if (ncol(faces) != 3L) {
    stop("faces must be an m x 3 integer matrix of vertex indices.")
  }
  if (length(vertex_id) != nrow(vertices)) {
    stop("length(vertex_id) must equal nrow(vertices).")
  }
  # Unlabelled vertices are in no ROI. They get a stand-in label that differs
  # from every real one, so an ROI's border with them is found like any other.
  roi_ids_all <- sort(unique(vertex_id))
  unlabelled <- NULL
  if (anyNA(vertex_id)) {
    unlabelled <- if (!length(roi_ids_all)) 0L else
      if (is.character(vertex_id)) paste0(max(roi_ids_all), "_") else
        min(roi_ids_all) - 1L
    vertex_id[is.na(vertex_id)] <- unlabelled
  }
  if (any(faces < 1L) || any(faces > nrow(vertices))) {
    stop("faces must reference vertex indices between 1 and nrow(vertices).")
  }

  # ROI ids per face vertex
  if (verbose) message("Preparing face ROI ids...")
  faces_roi_ids <- matrix(vertex_id[faces], ncol = 3L)

  if (boundary_method == "faces") {
    # A face is on a boundary if any pair of its vertices differ in ROI id.
    is_boundary <- faces_roi_ids[, 1L] != faces_roi_ids[, 2L] |
                   faces_roi_ids[, 2L] != faces_roi_ids[, 3L] |
                   faces_roi_ids[, 1L] != faces_roi_ids[, 3L]
    return(list(
      boundary = is_boundary,
      boundary_roi_id = NULL,
      roi_components = NULL,
      boundary_verts = NULL
    ))
  }

  if (boundary_method == "midpoint") {
    # midpoint method --------------------------------------------------------
    # Draw a single crisp contour that runs *between* differing labels, along
    # the midpoints of the edges that separate them. Each boundary face
    # contributes one segment (two distinct labels) or three segments meeting
    # at the face centroid (three distinct labels). Adjacent faces share an
    # edge -- and therefore its midpoint -- so the per-face segments join up
    # into continuous, single-width contours with no double lines.
    L1 <- faces_roi_ids[, 1L]
    L2 <- faces_roi_ids[, 2L]
    L3 <- faces_roi_ids[, 3L]
    v1 <- faces[, 1L]
    v2 <- faces[, 2L]
    v3 <- faces[, 3L]

    M12 <- (vertices[v1, , drop = FALSE] + vertices[v2, , drop = FALSE]) / 2
    M23 <- (vertices[v2, , drop = FALSE] + vertices[v3, , drop = FALSE]) / 2
    M31 <- (vertices[v3, , drop = FALSE] + vertices[v1, , drop = FALSE]) / 2

    d12 <- L1 != L2
    d23 <- L2 != L3
    d31 <- L3 != L1
    ndiff <- d12 + d23 + d31           # 0, 2, or 3 for a triangle

    two <- ndiff == 2L
    # In a two-label face exactly one edge has equal endpoints; the "odd"
    # vertex is the one shared by the two differing edges.
    m_odd1 <- two & !d23               # edges (1,2) and (3,1) differ -> odd = v1
    m_odd2 <- two & !d31               # edges (1,2) and (2,3) differ -> odd = v2
    m_odd3 <- two & !d12               # edges (2,3) and (3,1) differ -> odd = v3
    three <- ndiff == 3L

    starts <- rbind(M12[m_odd1, , drop = FALSE],
                    M12[m_odd2, , drop = FALSE],
                    M23[m_odd3, , drop = FALSE])
    ends   <- rbind(M31[m_odd1, , drop = FALSE],
                    M23[m_odd2, , drop = FALSE],
                    M31[m_odd3, , drop = FALSE])
    seg_roi <- c(L1[m_odd1], L2[m_odd2], L3[m_odd3])
    seg_vid <- c(v1[m_odd1], v2[m_odd2], v3[m_odd3])

    if (any(three)) {
      cen <- (vertices[v1[three], , drop = FALSE] +
              vertices[v2[three], , drop = FALSE] +
              vertices[v3[three], , drop = FALSE]) / 3
      starts <- rbind(starts, cen, cen, cen)
      ends   <- rbind(ends, M12[three, , drop = FALSE],
                            M23[three, , drop = FALSE],
                            M31[three, , drop = FALSE])
      seg_roi <- c(seg_roi, L1[three], L2[three], L3[three])
      seg_vid <- c(seg_vid, v1[three], v2[three], v3[three])
    }

    roi_components <- .roi_component_counts(faces, vertex_id, roi_ids_all)

    nseg <- nrow(starts)
    if (is.null(nseg) || nseg == 0L) {
      return(list(boundary = list(), boundary_roi_id = integer(0L),
                  roi_components = roi_components,
                  boundary_verts = list()))
    }

    if (!is.null(unlabelled)) seg_roi[seg_roi == unlabelled] <- NA
    boundary <- lapply(seq_len(nseg), function(i) {
      rbind(starts[i, ], ends[i, ])
    })
    boundary_verts <- lapply(seg_vid, function(v) c(v, v))

    return(list(
      boundary = boundary,
      boundary_roi_id = as.integer(seg_roi),
      roi_components = roi_components,
      boundary_verts = boundary_verts
    ))
  }

  # edge_vertices method ----------------------------------------------------

  if (verbose) message("Computing ROI boundary paths...")
  res <- roi_boundary_loops_cpp(vertices, faces, as.integer(vertex_id))
  if (!is.null(unlabelled)) {
    keep <- res$boundary_roi_id != unlabelled
    for (part in c("boundary", "boundary_roi_id", "boundary_verts", "closed")) {
      res[[part]] <- res[[part]][keep]
    }
    res$roi_components <- res$roi_components[res$roi_ids != unlabelled]
  }
  res$roi_ids <- NULL
  res
}

# Number of connected components of each ROI, joining vertices that share a mesh
# edge and a label.
.roi_component_counts <- function(faces, vertex_id, roi_ids) {
  edges <- rbind(faces[, c(1L, 2L)], faces[, c(2L, 3L)], faces[, c(3L, 1L)])
  same <- which(vertex_id[edges[, 1L]] == vertex_id[edges[, 2L]])
  g <- igraph::make_graph(as.vector(t(edges[same, , drop = FALSE])),
                          n = length(vertex_id), directed = FALSE)
  first <- !duplicated(igraph::components(g)$membership)
  tabulate(match(vertex_id[first], roi_ids), nbins = length(roi_ids))
}


#' Find boundaries for a \code{NeuroSurface} object
#'
#' @param x A \code{\linkS4class{NeuroSurface}} object whose \code{data} slot
#'   contains integer ROI labels. Every vertex of the geometry needs a label;
#'   \code{indices} may list the vertices in any order.
#' @param method Boundary method passed to \code{\link{find_roi_boundaries}}.
#'   One of \code{"midpoint"} (default, crisp single-width contours),
#'   \code{"edge_vertices"}, \code{"faces"}, or \code{"smooth"}.
#' @param ... Additional arguments passed to \code{\link{find_roi_boundaries}}.
#'
#' @return A list as returned by \code{\link{find_roi_boundaries}}.
#'
#' @seealso \code{\link{find_roi_boundaries}}
#' @rdname findBoundaries-methods
#' @export
setMethod(
  f = "findBoundaries",
  signature = "NeuroSurface",
  definition = function(x, method = c("midpoint", "edge_vertices", "faces",
                                      "smooth"), ...) {
    method <- match.arg(method)

    geom <- x@geometry
    if (is.null(geom) || !inherits(geom, "SurfaceGeometry")) {
      stop("Invalid or missing geometry in NeuroSurface object.")
    }

    mesh <- geom@mesh
    if (is.null(mesh)) {
      stop("Missing mesh in SurfaceGeometry object.")
    }

    verts <- t(mesh$vb[1:3, , drop = FALSE])
    faces <- t(mesh$it)

    region_ids <- x@data
    if (length(region_ids) != nrow(verts)) {
      stop("Length of x@data must match number of vertices in geometry.")
    }
    # Labels are stored in the order of `indices`; faces refer to vertex ids.
    region_ids[x@indices] <- region_ids

    if (method != "smooth" && !all(region_ids == as.integer(region_ids))) {
      region_ids <- as.integer(region_ids)
    }

    if (method != "smooth" && length(unique(region_ids)) < 2L) {
      warning("Only one region present; no boundaries to detect.")
      return(list(
        boundary = list(),
        boundary_roi_id = integer(0L),
        roi_components = integer(0L),
        boundary_verts = list()
      ))
    }

    find_roi_boundaries(
      vertices = verts,
      faces = faces,
      vertex_id = region_ids,
      boundary_method = method,
      ...
    )
  }
)
