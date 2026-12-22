#' @noRd
#' @keywords internal
hk <- function(x, sigma=1) {
  exp((-x^2)/(2*sigma^2))
}

#' @noRd
#' @keywords internal
get_mode <- function(v) {

  uniqv <- unique(v)
  uniqv[which.max(tabulate(match(v, uniqv)))]
}

#' Apply affine transform to vertex coordinates
#'
#' @param coords Nx3 matrix of coordinates
#' @param xform 4x4 affine transformation matrix
#' @return Nx3 matrix of transformed coordinates
#' @noRd
#' @keywords internal
.ns_apply_affine <- function(coords, xform) {
  if (identical(xform, diag(4))) {
    return(coords)
  }
  # coords is Nx3, xform is 4x4

  # world = xform %*% [x, y, z, 1]^T
  n <- nrow(coords)
  hom <- cbind(coords, rep(1, n))  # Nx4 homogeneous coords
  transformed <- hom %*% t(xform)  # Nx4

  transformed[, 1:3, drop = FALSE]
}

#' @noRd
#' @keywords internal
.ns_vertex_normals_coords <- function(coords, faces) {
  # faces expected 1-based (as stored in SurfaceGeometry@mesh$it)
  if (is.null(dim(faces))) {
    faces <- t(faces)
  }
  if (ncol(faces) != 3) {
    stop("faces must have 3 columns (triangles).")
  }

  f1 <- faces[, 1]
  f2 <- faces[, 2]
  f3 <- faces[, 3]

  v1 <- coords[f1, , drop = FALSE]
  v2 <- coords[f2, , drop = FALSE]
  v3 <- coords[f3, , drop = FALSE]

  e1 <- v2 - v1
  e2 <- v3 - v1

  fn <- cbind(
    e1[, 2] * e2[, 3] - e1[, 3] * e2[, 2],
    e1[, 3] * e2[, 1] - e1[, 1] * e2[, 3],
    e1[, 1] * e2[, 2] - e1[, 2] * e2[, 1]
  )

  # Sum the (area-weighted) normals of the faces around each vertex.
  sums <- rowsum(rbind(fn, fn, fn), c(f1, f2, f3))
  vn <- matrix(0, nrow(coords), 3)
  vn[as.integer(rownames(sums)), ] <- sums

  lens <- sqrt(rowSums(vn^2))
  keep <- lens > 0
  vn[keep, ] <- vn[keep, ] / lens[keep]
  vn
}

#' World coordinates of the white and pial vertices
#'
#' Each surface is moved by its own `surf_to_world` transform.
#' @noRd
#' @keywords internal
.ns_ribbon_coords <- function(surf_wm, surf_pial) {
  wm <- vertices(surf_wm)
  pial <- vertices(surf_pial)
  if (nrow(wm) != nrow(pial)) {
    stop("surf_wm and surf_pial must have the same number of vertices (",
         nrow(wm), " and ", nrow(pial), ").", call. = FALSE)
  }
  wm_xform <- surf_to_world(surf_wm)
  pial_xform <- surf_to_world(surf_pial)
  is_identity <- function(x) isTRUE(all.equal(x, diag(4), check.attributes = FALSE))
  if (is_identity(wm_xform) != is_identity(pial_xform)) {
    stop("Only one of surf_wm and surf_pial has a non-identity ",
         "'surf_to_world', and each surface is moved by its own. If they ",
         "share a coordinate system, set the same transform on both, e.g. ",
         "surf_to_world(surf_pial) <- surf_to_world(surf_wm).",
         call. = FALSE)
  }
  list(wm = .ns_apply_affine(wm, wm_xform),
       pial = .ns_apply_affine(pial, pial_xform))
}

#' Sample points for each vertex
#'
#' @return An `n_vertices x n_samples x 3` array. Attribute "offset" gives each
#'   sample's distance from the ribbon midpoint, in arbitrary units.
#' @keywords internal
#' @noRd
.ns_make_samples <- function(va, vb, faces,
                             sampling = c("midpoint", "normal_line", "thickness"),
                             n_samples = NULL,
                             depth = NULL,
                             radius = 3) {
  sampling <- match.arg(sampling)
  n_vertices <- nrow(va)
  if (!is.null(n_samples) &&
      (!is.numeric(n_samples) || length(n_samples) != 1L ||
       !is.finite(n_samples) || n_samples < 1 || n_samples != floor(n_samples))) {
    stop("'n_samples' must be one positive whole number.", call. = FALSE)
  }

  if (sampling == "midpoint") {
    pts <- (va + vb) / 2
    return(structure(array(pts, dim = c(n_vertices, 1, 3)), offset = 0))
  }

  if (sampling == "thickness") {
    if (!is.null(depth)) {
      frac <- depth
    } else {
      n_samples <- if (is.null(n_samples)) 5L else n_samples
      # A single sample belongs at the midpoint, not on the white surface.
      frac <- if (n_samples == 1) 0.5 else seq(0, 1, length.out = n_samples)
    }
    pts <- array(NA_real_, dim = c(n_vertices, length(frac), 3))
    delta <- vb - va
    for (i in seq_along(frac)) {
      pts[, i, ] <- va + frac[i] * delta
    }
    return(structure(pts, offset = abs(frac - 0.5)))
  }

  # normal_line
  base <- (va + vb) / 2
  n_samples <- if (is.null(n_samples)) 7L else n_samples
  offsets <- if (!is.null(depth)) {
    depth * radius
  } else if (n_samples == 1) {
    0
  } else {
    seq(-radius, radius, length.out = n_samples)
  }

  normals <- .ns_vertex_normals_coords(base, faces)
  pts <- array(NA_real_, dim = c(n_vertices, length(offsets), 3))
  for (i in seq_along(offsets)) {
    pts[, i, ] <- base + normals * offsets[i]
  }
  structure(pts, offset = abs(offsets))
}

#' Sample a volume on its native voxel grid
#' @keywords internal
#' @noRd
.ns_sample_volume <- function(vol, coords, interpolation = c("nearest", "linear"),
                              mask = NULL, fill = 0, na_rm = FALSE) {
  interpolation <- match.arg(interpolation)
  grid <- neuroim2::coord_to_grid(vol, coords)
  dims <- dim(vol)[seq_len(3L)]
  vals <- as.vector(as.array(vol))
  usable <- is.finite(vals)
  if (!is.null(mask)) {
    mask_vec <- as.logical(mask[])
    if (length(mask_vec) != prod(dims)) {
      stop("mask must be the same size as vol", call. = FALSE)
    }
    usable <- usable & !is.na(mask_vec) & mask_vec
  }

  # Linear voxel index, or NA when outside the grid or not usable.
  voxel <- function(x, y, z) {
    x[x < 1 | x > dims[1L] | y < 1 | y > dims[2L] | z < 1 | z > dims[3L]] <- NA
    idx <- x + dims[1L] * ((y - 1) + dims[2L] * (z - 1))
    idx[!usable[idx]] <- NA
    idx
  }

  n <- nrow(grid)
  value <- rep(fill, n)

  if (identical(interpolation, "nearest")) {
    idx <- voxel(round(grid[, 1L]), round(grid[, 2L]), round(grid[, 3L]))
    valid <- !is.na(idx)
    value[valid] <- vals[idx[valid]]
    return(list(value = value, valid = valid))
  }

  lower <- floor(grid)
  frac <- grid - lower
  numerator <- numeric(n)
  weight_sum <- numeric(n)
  invalid_weight <- logical(n)

  for (dx in 0:1) for (dy in 0:1) for (dz in 0:1) {
    weight <- (if (dx == 0L) 1 - frac[, 1L] else frac[, 1L]) *
      (if (dy == 0L) 1 - frac[, 2L] else frac[, 2L]) *
      (if (dz == 0L) 1 - frac[, 3L] else frac[, 3L])
    contributes <- weight > sqrt(.Machine$double.eps)
    idx <- voxel(lower[, 1L] + dx, lower[, 2L] + dy, lower[, 3L] + dz)
    pos <- which(contributes & !is.na(idx))
    numerator[pos] <- numerator[pos] + weight[pos] * vals[idx[pos]]
    weight_sum[pos] <- weight_sum[pos] + weight[pos]
    invalid_weight <- invalid_weight | (contributes & is.na(idx))
  }

  valid <- weight_sum > 0
  if (!isTRUE(na_rm)) {
    valid <- valid & !invalid_weight
  }
  value[valid] <- numerator[valid] / weight_sum[valid]
  list(value = value, valid = valid)
}

#' First entry of each row of `values` with the smallest `score`
#'
#' @param keep logical matrix of admissible entries
#' @noRd
#' @keywords internal
.ns_row_pick <- function(values, score, keep) {
  best <- rep(Inf, nrow(values))
  out <- rep(NA_real_, nrow(values))
  for (j in seq_len(ncol(values))) {
    better <- keep[, j] & score[, j] < best
    out[better] <- values[better, j]
    best[better] <- score[better, j]
  }
  out
}

#' Most frequent admissible value of each row, ties to the first seen
#' @noRd
#' @keywords internal
.ns_row_mode <- function(values, keep) {
  vapply(seq_len(nrow(values)), function(i) {
    x <- values[i, keep[i, ]]
    if (length(x)) as.numeric(get_mode(x)) else NA_real_
  }, numeric(1))
}

#' Combine depth samples into one value per vertex
#'
#' @param offset distance of each sample (column) from the ribbon midpoint
#' @return List with `value` and `valid`
#' @noRd
#' @keywords internal
.ns_aggregate_samples <- function(values, valid, aggregate, offset) {
  any_valid <- rowSums(valid) > 0
  value <- switch(
    aggregate,
    mean = {
      values[!valid] <- 0
      rowSums(values) / rowSums(valid)
    },
    mode = .ns_row_mode(values, valid),
    closest = .ns_row_pick(values, matrix(offset, nrow(values), ncol(values),
                                          byrow = TRUE), valid),
    stop("Unknown depth aggregation.", call. = FALSE)
  )
  list(value = value, valid = any_valid)
}

#' Combine neighbouring voxels into one value per vertex
#'
#' @param values,distance matrices with one row per vertex and one column per
#'   candidate voxel. Missing values are not candidates.
#' @return List with `value` and `valid`
#' @noRd
#' @keywords internal
.ns_combine_neighbors <- function(values, distance, dthresh, fun, sigma) {
  keep <- distance < dthresh & !is.na(values)
  value <- switch(
    fun,
    avg = {
      # Weights relative to the nearest candidate cannot all underflow.
      nearest <- .ns_row_pick(distance, distance, keep)
      weight <- exp((nearest^2 - distance^2) / (2 * sigma^2))
      weight[!keep] <- 0
      values[!keep] <- 0
      rowSums(weight * values) / rowSums(weight)
    },
    nn = .ns_row_pick(values, distance, keep),
    mode = .ns_row_mode(values, keep),
    stop("Unknown mapping function.")
  )
  list(value = value, valid = rowSums(keep) > 0)
}

#' Heat-flow smoothing operator on a triangle mesh
#'
#' Smoothing by a Gaussian of standard deviation sigma equals heat flow for time
#' `sigma^2 / 2`. The flow is discretised with cotangent edge weights and
#' solved in implicit steps, which are stable for any mesh and any FWHM and add
#' exactly the requested variance. The mass matrix is the mean of the lumped and
#' consistent ones, which cancels the leading dispersion error; without it,
#' white noise comes out noticeably rougher than requested when the FWHM is
#' only a few edge lengths.
#'
#' @param coords vertex coordinates in mm
#' @param faces one-based triangles
#' @param fwhm full width at half maximum, in mm
#' @param valid logical; vertices that hold data. Only faces whose corners are
#'   all valid conduct, so missing vertices act as an insulating boundary.
#' @return List with the vertices it applies to, the mass matrix, the factorised
#'   step and the number of steps
#' @noRd
#' @keywords internal
.ns_heat_operator <- function(coords, faces, fwhm, valid, n_steps = 20L) {
  faces <- faces[valid[faces[, 1L]] & valid[faces[, 2L]] & valid[faces[, 3L]], ,
                 drop = FALSE]
  verts <- sort(unique(as.vector(faces)))
  if (!length(verts)) return(list(verts = verts))
  a <- match(faces[, 1L], verts)
  b <- match(faces[, 2L], verts)
  c <- match(faces[, 3L], verts)
  xyz <- coords[verts, , drop = FALSE]
  n <- length(verts)

  ab <- xyz[b, , drop = FALSE] - xyz[a, , drop = FALSE]
  ac <- xyz[c, , drop = FALSE] - xyz[a, , drop = FALSE]
  bc <- xyz[c, , drop = FALSE] - xyz[b, , drop = FALSE]
  sq <- cbind(rowSums(ab^2), rowSums(ac^2), rowSums(bc^2))
  dot <- rowSums(ab * ac)
  # Twice the face area, kept away from zero for degenerate faces.
  scale <- pmax(rowSums(sq), 1e-12 * max(sq), .Machine$double.xmin)
  area2 <- pmax(sqrt(pmax(sq[, 1L] * sq[, 2L] - dot^2, 0)), 1e-6 * scale)

  symmetric <- function(x_bc, x_ac, x_ab) {
    Matrix::forceSymmetric(Matrix::sparseMatrix(
      i = c(b, c, a, c, a, b), j = c(c, b, c, a, b, a),
      x = c(x_bc, x_bc, x_ac, x_ac, x_ab, x_ab), dims = c(n, n)
    ))
  }
  # Half the cotangent of the angle opposite each edge. Obtuse angles give
  # negative weights; dropping them would widen the kernel.
  weights <- symmetric(dot / area2 / 2,
                       -rowSums(ab * bc) / area2 / 2,
                       rowSums(ac * bc) / area2 / 2)
  stiffness <- Matrix::Diagonal(x = Matrix::rowSums(weights)) - weights

  shared <- symmetric(area2 / 48, area2 / 48, area2 / 48)
  corner <- rowsum(rep(area2 / 6, 3L), c(a, b, c))[, 1L]
  mass <- Matrix::forceSymmetric(
    Matrix::Diagonal(x = corner - Matrix::rowSums(shared)) + shared
  )

  sigma <- fwhm / sqrt(8 * log(2))
  step <- sigma^2 / 2 / n_steps
  list(verts = verts, mass = mass, n_steps = n_steps,
       factor = Matrix::Cholesky(
         Matrix::forceSymmetric(mass + step * stiffness), LDL = FALSE
       ))
}

#' Smooth vertex values to a given FWHM
#'
#' Non-finite values are treated as missing: they are returned unchanged and do
#' not influence other vertices.
#'
#' @param cache optional environment holding the operator of the last call
#' @noRd
#' @keywords internal
.ns_surface_smooth_mm <- function(values, coords, faces, fwhm, cache = NULL) {
  if (fwhm <= 0) return(values)
  valid <- is.finite(values)
  key <- list(fwhm = fwhm, valid = valid)
  if (!is.null(cache) && identical(cache$key, key)) {
    op <- cache$op
  } else {
    op <- .ns_heat_operator(coords, faces, fwhm, valid)
    if (!is.null(cache)) {
      cache$op <- op
      cache$key <- key
    }
  }
  if (!length(op$verts)) return(values)

  x <- values[op$verts]
  bounds <- range(x)
  for (i in seq_len(op$n_steps)) {
    x <- as.vector(Matrix::solve(op$factor, op$mass %*% x, system = "A"))
  }
  # Heat flow never exceeds the range of its input; discretisation can, slightly.
  values[op$verts] <- pmin(pmax(x, bounds[1L]), bounds[2L])
  values
}

#' Smooth mapped values, then fill the vertices that received none
#' @noRd
#' @keywords internal
.ns_finish_mapping <- function(mapped, surf, coords, fwhm, fill, cache = NULL) {
  value <- as.numeric(mapped$value)
  value[!mapped$valid] <- NA_real_
  value <- .ns_surface_smooth_mm(value, coords, t(surf@mesh$it), fwhm, cache)
  value[!mapped$valid] <- fill
  NeuroSurface(surf, seq_along(value), value)
}

#' @noRd
#' @keywords internal
.ns_check_volume <- function(vol, name) {
  if (!is.null(dim(vol)) && length(dim(vol)) != 3L) {
    stop("'", name, "' must be a 3D volume; map the frames of a 4D image one ",
         "at a time.", call. = FALSE)
  }
}

#' Dimensions and voxel-to-world transform of a volume
#' @noRd
#' @keywords internal
.ns_volume_grid <- function(vol) {
  list(dim = as.integer(dim(vol)),
       trans = if (is(vol, "NeuroVol")) {
         unname(neuroim2::trans(neuroim2::space(vol)))
       })
}

#' Map values from a 3D volume to a surface in the same coordinate space
#'
#' This function maps values from a 3D volume to a surface representation,
#' allowing for different mapping strategies.
#'
#' @param surf_wm The white matter (inner) surface, typically of class \code{SurfaceGeometry}.
#' @param surf_pial The pial (outer) surface, typically of class \code{SurfaceGeometry}.
#'   It must have the same vertices as \code{surf_wm}. Each surface is moved to
#'   world coordinates by its own \code{\link{surf_to_world}} transform.
#' @param vol An image volume of type \code{NeuroVol} that is to be mapped to the surface.
#' @param mask A mask defining valid voxels. In the legacy KNN contract, NULL
#'   retains historical behavior and treats only finite non-zero voxels as
#'   candidates. Explicit nearest/linear interpolation samples the full finite
#'   voxel grid, including zeros; an explicit mask restricts that grid.
#' @param fun The mapping function to use. Options are:
#'   \itemize{
#'     \item "avg": Average of nearby voxels (default)
#'     \item "nn": Nearest neighbor
#'     \item "mode": Most frequent value among nearby voxels
#'   }
#' @param knn The number of nearest neighbors in the legacy KNN contract.
#' @param sigma Legacy Gaussian-KNN bandwidth.
#' @param dthresh Legacy KNN distance cutoff. Explicit nearest and linear
#'   interpolation instead use grid bounds and mask validity.
#' @param fill Value used when no valid sample is available. For strict linear
#'   interpolation this includes an out-of-volume, NA, or masked corner; with
#'   \code{na_rm = TRUE}, remaining corner weights are renormalized instead.
#' @param sampling How to place sample points relative to the white/pial pair.
#'   Options are:
#'   \itemize{
#'     \item "midpoint" (default): original behaviour, samples at the midpoint between white and pial.
#'     \item "thickness": samples along the white-to-pial line at fractions given by \code{depth} or evenly spaced.
#'     \item "normal_line": samples along the vertex normal centred on the midpoint, spanning \code{radius} in both directions (or using \code{depth} offsets).
#'   }
#' @param n_samples Number of samples per vertex for \code{sampling != "midpoint"} when \code{depth} is not supplied. A single sample is placed at the midpoint.
#' @param depth Optional numeric vector controlling sampling positions; interpreted as fractions of thickness (for "thickness") or multiples of \code{radius} (for "normal_line").
#' @param radius Radius (in world units, normally mm) for normal-line sampling when
#'   \code{sampling = "normal_line"}; also used as the distance scale when
#'   interpreting \code{depth} offsets for that mode.
#' @param knn Number of cached nearest voxel candidates per surface sample.
#' @param dthresh Maximum cached candidate distance in volume world-coordinate
#'   units.
#' @param sampler Optional surface sampler object created by \code{surface_sampler()}.
#'   When provided, the sampler is reused and other sampling-related arguments are ignored;
#'   \code{fun}, \code{sigma}, \code{fill} and \code{surface_smooth_fwhm} still apply.
#' @param interpolation Voxel interpolation contract. \code{"legacy"}
#'   (default) preserves the historical midpoint Gaussian-KNN path and the
#'   historical nearest-sample path for multi-depth sampling. \code{"nearest"}
#'   samples the full voxel grid, including zero-valued voxels. \code{"linear"}
#'   performs trilinear interpolation of the scalar field at each sample point.
#' @param aggregate Explicit aggregation across cortical-depth samples for
#'   non-legacy interpolation: \code{"mean"}, categorical \code{"mode"}, or
#'   \code{"closest"} (the valid sample nearest the ribbon midpoint). If NULL,
#'   it is inferred from \code{fun} for compatibility.
#' @param na_rm For trilinear interpolation, whether a sample may renormalize
#'   interpolation weights after NA, masked, or out-of-volume corners are
#'   removed. The default FALSE returns \code{fill} for that sample, preventing
#'   interpolation across a missing-data or mask boundary.
#' @param surface_smooth_fwhm Full width at half maximum, in mm, of Gaussian
#'   smoothing along the surface, applied after mapping. Zero (default) disables
#'   it. See the section on surface smoothing.
#'
#' @section Surface smoothing:
#' Values are smoothed by heat flow on the \code{surf_wm} mesh, in world
#' coordinates, for the time that corresponds to a Gaussian of the requested
#' FWHM. Distances therefore follow the folded surface rather than cutting
#' across sulci. A constant map is unchanged. Vertices that received no value
#' are left out of the smoothing, neither contributing to their neighbours nor
#' receiving values from them, and are set to \code{fill} afterwards.
#'
#' The mesh limits how little smoothing can be delivered: use an FWHM of at
#' least two mean edge lengths. Below that, the result depends on the local
#' triangulation.
#'
#' @return A \code{NeuroSurface} object containing the mapped values.
#'
#' @examples
#' \donttest{
#' # Load standard white and pial surfaces from the package
#' wm_surf_file <- system.file("extdata", "std.8_lh.white.asc", package = "neurosurf")
#' pial_surf_file <- system.file("extdata", "std.8_lh.pial.asc", package = "neurosurf")
#'
#' surf_wm <- read_surf_geometry(wm_surf_file)
#' surf_pial <- read_surf_geometry(pial_surf_file)
#'
#' # Create a dummy volume for demonstration purposes
#' bb <- matrix(c(-80, 80, -120, 80, -60, 90), 3, 2, byrow = TRUE)
#' spacing <- c(1, 1, 1)
#' dims <- ceiling(abs(bb[,2] - bb[,1]) / spacing)
#' origin <- bb[,1]
#' sp <- neuroim2::NeuroSpace(dims, spacing, origin)
#' vol <- neuroim2::NeuroVol(rnorm(prod(dims)), sp)
#'
#' # Map volume to surface using average mapping
#' mapped_surf <- vol_to_surf(surf_wm, surf_pial, vol, fun = "avg")
#' print(mapped_surf)
#' }
#'
#' @export
#' @importFrom FNN get.knnx
#' @importFrom neuroim2 index_to_coord NeuroSpace NeuroVol
vol_to_surf <- function(surf_wm, surf_pial, vol, mask = NULL, 
                        fun = c("avg", "nn", "mode"), knn = 6, sigma = 8,
                        dthresh = sigma * 2, fill = 0,
                        sampling = c("midpoint", "normal_line", "thickness"),
                        n_samples = NULL,
                        depth = NULL,
                        radius = 3,
                        sampler = NULL,
                        interpolation = c("legacy", "nearest", "linear"),
                        aggregate = NULL,
                        na_rm = FALSE,
                        surface_smooth_fwhm = 0) {
  fun <- match.arg(fun)
  sampling <- match.arg(sampling)
  interpolation <- match.arg(interpolation)

  if (!is.numeric(surface_smooth_fwhm) ||
      length(surface_smooth_fwhm) != 1L ||
      !is.finite(surface_smooth_fwhm) || surface_smooth_fwhm < 0) {
    stop("'surface_smooth_fwhm' must be a non-negative numeric scalar.",
         call. = FALSE)
  }
  if (!is.logical(na_rm) || length(na_rm) != 1L || is.na(na_rm)) {
    stop("'na_rm' must be TRUE or FALSE.", call. = FALSE)
  }
  if (is.null(aggregate)) {
    aggregate <- switch(fun, avg = "mean", nn = "closest", mode = "mode")
  }
  aggregate <- match.arg(aggregate, c("mean", "mode", "closest"))
  if (identical(interpolation, "linear") && identical(aggregate, "mode")) {
    stop("aggregate = 'mode' is invalid with linear interpolation.",
         call. = FALSE)
  }
  .ns_check_volume(vol, "vol")

  if (!is.null(sampler)) {
    if (!identical(interpolation, "legacy")) {
      stop("A reusable sampler currently supports interpolation = 'legacy' only.",
           call. = FALSE)
    }
    return(.ns_apply_surface_sampler(sampler, vol, fun = fun,
                                     sigma = sigma, fill = fill,
                                     fwhm = surface_smooth_fwhm))
  }

  ribbon <- .ns_ribbon_coords(surf_wm, surf_pial)
  va <- ribbon$wm
  vb <- ribbon$pial

  # The legacy KNN contract selects candidate voxels up front and historically
  # treats zero-valued voxels as absent when no mask is supplied. Explicit
  # nearest/linear interpolation instead samples the full grid; zeros remain
  # legitimate scalar values and mask/NA validity is handled per sample.
  if (!identical(interpolation, "legacy")) {
    if (identical(sampling, "thickness") && is.null(depth) &&
        is.null(n_samples)) {
      depth <- seq(0.1, 0.9, length.out = 5L)
    }
    faces <- t(surf_wm@mesh$it)
    samples <- .ns_make_samples(
      va, vb, faces,
      sampling = sampling,
      n_samples = n_samples,
      depth = depth,
      radius = radius
    )
    n_vertices <- dim(samples)[1L]
    n_samp <- dim(samples)[2L]
    sample_mat <- matrix(samples, ncol = 3L)
    sampled <- .ns_sample_volume(
      vol = vol,
      coords = sample_mat,
      interpolation = interpolation,
      mask = mask,
      fill = fill,
      na_rm = na_rm
    )
    vals_mat <- matrix(sampled$value, nrow = n_vertices, ncol = n_samp)
    valid_mat <- matrix(sampled$valid, nrow = n_vertices, ncol = n_samp)
    mapped <- .ns_aggregate_samples(
      vals_mat, valid_mat, aggregate = aggregate,
      offset = attr(samples, "offset")
    )
    return(.ns_finish_mapping(mapped, surf_wm, va, surface_smooth_fwhm, fill))
  }

  # Build index set from mask if supplied; otherwise use non-zero voxels.
  if (!is.null(mask)) {
    mask_vec <- as.logical(mask[])
    if (length(mask_vec) != length(vol)) {
      stop("mask must be the same size as vol")
    }
    indices <- which(mask_vec & !is.na(vol[]))
  } else {
    indices <- which(!is.na(vol[]) & vol[] != 0)
  }

  if (length(indices) == 0) {
    stop("No voxels available for mapping (check mask or volume contents).")
  }

  volgrid <- neuroim2::index_to_coord(vol, indices)

  # Legacy path: original midpoint + KNN behaviour for exact backward compatibility
  legacy_midpoint <- sampling == "midpoint" &&
    (is.null(n_samples) || n_samples == 1) &&
    is.null(depth)

  if (legacy_midpoint) {
    k_eff <- min(knn, nrow(volgrid))
    if (k_eff < 1) {
      stop("Not enough voxels to perform nearest-neighbor search.")
    }
    if (k_eff < knn) {
      warning("Fewer available voxels than 'knn'; using k = ", k_eff)
    }

    nnres <- FNN::get.knnx(volgrid, (va + vb) / 2, k = k_eff)
    vals_mat <- matrix(as.vector(vol[indices[as.vector(nnres$nn.index)]]),
                       nrow = nrow(va))
    dist_mat <- nnres$nn.dist
  } else {
    faces <- t(surf_wm@mesh$it)
    samples <- .ns_make_samples(
      va, vb, faces,
      sampling = sampling,
      n_samples = n_samples,
      depth = depth,
      radius = radius
    )

    n_vertices <- dim(samples)[1]
    n_samp <- dim(samples)[2]

    sample_mat <- matrix(samples, ncol = 3L)

    knn_res <- FNN::get.knnx(volgrid, sample_mat, k = 1)
    vals <- vol[indices[knn_res$nn.index[, 1]]]
    dists <- knn_res$nn.dist[, 1]

    vals_mat <- matrix(vals, nrow = n_vertices, ncol = n_samp, byrow = FALSE)
    dist_mat <- matrix(dists, nrow = n_vertices, ncol = n_samp, byrow = FALSE)
  }

  mapped <- .ns_combine_neighbors(vals_mat, dist_mat, dthresh, fun, sigma)
  .ns_finish_mapping(mapped, surf_wm, va, surface_smooth_fwhm, fill)
}


#' Build a reusable surface sampler for multi-frame volumes
#'
#' @description
#' Precompute voxel neighbors and distances for each surface vertex so that
#' repeated volume-to-surface projections (e.g., 4D time series) can be done
#' quickly without rebuilding nearest-neighbor searches.
#'
#' @param surf_wm White-matter (inner) surface, \code{SurfaceGeometry}.
#' @param surf_pial Pial (outer) surface, \code{SurfaceGeometry}.
#' @param vol_template A \code{NeuroVol} used to define voxel space and
#'   candidate voxels (via \code{mask} or non-zero entries).
#' @param mask Optional mask limiting candidate voxels; if \code{NULL}, all
#'   non-zero voxels in \code{vol_template} are used.
#' @inheritParams vol_to_surf
#' @param radius Radius (in world units, normally mm) for normal-line sampling when
#'   \code{sampling = "normal_line"}; also used as the distance scale when
#'   interpreting \code{depth} offsets for that mode.
#'
#' @return A list with class \code{"surface_sampler"} containing precomputed
#'   neighbor indices and distances for each vertex.
#'
#' @examples
#' \donttest{
#' # Requires white and pial surfaces plus a template volume
#' # wm <- read_surf_geometry("lh.white")
#' # pial <- read_surf_geometry("lh.pial")
#' # template_vol <- neuroim2::read_vol("template.nii")
#' # sampler <- surface_sampler(wm, pial, template_vol)
#' }
#'
#' @export
surface_sampler <- function(surf_wm, surf_pial, vol_template,
                            mask = NULL,
                            sampling = c("midpoint", "normal_line", "thickness"),
                            n_samples = NULL,
                            depth = NULL,
                            radius = 3,
                            knn = 6,
                            dthresh = 16) {
  sampling <- match.arg(sampling)

  .ns_check_volume(vol_template, "vol_template")
  ribbon <- .ns_ribbon_coords(surf_wm, surf_pial)
  va <- ribbon$wm
  vb <- ribbon$pial

  if (!is.null(mask)) {
    mask_vec <- as.logical(mask[])
    if (length(mask_vec) != length(vol_template)) {
      stop("mask must be the same size as vol_template")
    }
    indices <- which(mask_vec & !is.na(vol_template[]))
  } else {
    indices <- which(!is.na(vol_template[]) & vol_template[] != 0)
  }

  if (length(indices) == 0) {
    stop("No voxels available for sampler construction (check mask or template volume).")
  }

  volgrid <- neuroim2::index_to_coord(vol_template, indices)

  samples <- .ns_make_samples(
    va, vb, t(surf_wm@mesh$it),
    sampling = sampling,
    n_samples = n_samples,
    depth = depth,
    radius = radius
  )

  n_vertices <- dim(samples)[1]
  n_samp <- dim(samples)[2]

  sample_mat <- matrix(samples, ncol = 3L)

  k_eff <- min(knn, nrow(volgrid))
  if (k_eff < 1) {
    stop("Not enough voxels to build sampler.")
  }

  nn_res <- FNN::get.knnx(volgrid, sample_mat, k = k_eff)

  # Rows of nn_res run over vertices within samples.
  idx_array <- array(nn_res$nn.index, dim = c(n_vertices, n_samp, k_eff))
  dist_array <- array(nn_res$nn.dist, dim = c(n_vertices, n_samp, k_eff))

  structure(
    list(
      indices = indices,
      nn_index = idx_array,
      nn_dist = dist_array,
      geometry = surf_wm,
      coords = va,
      grid = .ns_volume_grid(vol_template),
      # Reuses the last smoothing operator across the frames of a series.
      cache = new.env(parent = emptyenv()),
      params = list(
        sampling = sampling,
        n_samples = n_samples,
        depth = depth,
        radius = radius,
        knn = k_eff,
        dthresh = dthresh
      )
    ),
    class = "surface_sampler"
  )
}

#' Apply a precomputed surface sampler to a volume
#'
#' @param sampler A sampler object returned by \code{surface_sampler()}.
#' @param vol A \code{NeuroVol} with the same grid as the template used to
#'   build the sampler. Its missing voxels are skipped and the weights of the
#'   remaining cached neighbours are renormalised.
#' @param fun Aggregation function: "avg", "nn", or "mode".
#' @param sigma Bandwidth for Gaussian weights when \code{fun = "avg"}.
#' @param fill Value used when no valid voxels fall within \code{dthresh}.
#'
#' @return \code{NeuroSurface} with mapped data.
#'
#' @examples
#' \donttest{
#' # Requires surface sampler and volume data
#' # sampler <- surface_sampler(geometry, vol)
#' # result <- apply_surface_sampler(sampler, vol)
#' }
#'
#' @export
apply_surface_sampler <- function(sampler, vol, fun = c("avg", "nn", "mode"),
                                  sigma = 8, fill = 0) {
  fun <- match.arg(fun)
  .ns_apply_surface_sampler(sampler, vol, fun = fun, sigma = sigma, fill = fill)
}

#' @noRd
.ns_apply_surface_sampler <- function(sampler, vol, fun, sigma, fill,
                                      fwhm = 0) {
  stopifnot(inherits(sampler, "surface_sampler"))
  indices <- sampler$indices
  stopifnot(length(indices) > 0)
  .ns_check_volume(vol, "vol")
  grid <- .ns_volume_grid(vol)
  same_grid <- identical(grid$dim, sampler$grid$dim) &&
    (is.null(grid$trans) || is.null(sampler$grid$trans) ||
       isTRUE(all.equal(grid$trans, sampler$grid$trans, tolerance = 1e-5)))
  if (!same_grid) {
    stop("'vol' must have the same dimensions and voxel-to-world transform as ",
         "the template used to build the sampler.", call. = FALSE)
  }

  n_vertices <- dim(sampler$nn_index)[1]
  vals <- as.vector(vol[indices])
  mapped <- .ns_combine_neighbors(
    matrix(vals[as.vector(sampler$nn_index)], nrow = n_vertices),
    matrix(sampler$nn_dist, nrow = n_vertices),
    dthresh = sampler$params$dthresh, fun = fun, sigma = sigma
  )
  .ns_finish_mapping(mapped, sampler$geometry, sampler$coords, fwhm, fill,
                     cache = sampler$cache)
}


#' Extract sparse matrix triplets from a surface sampler
#'
#' @description
#' Converts a precomputed `surface_sampler` into sparse matrix triplet format
#' (i, j, x) suitable for constructing a dgCMatrix or for interop with other
#' packages (e.g., neurofunctor). The triplets represent a vertices × voxels
#' projection matrix with normalized Gaussian weights.
#'
#' @param sampler A sampler object returned by \code{surface_sampler()}.
#' @param sigma Bandwidth for Gaussian kernel weights. If NULL, uses the
#'   default from the sampler's dthresh (dthresh/2).
#' @param normalize Logical; if TRUE (default), weights for each vertex sum to 1.
#' @param min_weight Minimum weight threshold; entries below this are dropped.
#'   Default is 1e-10 to remove numerical noise.
#'
#' @return A list with class \code{"vol2surf_triplets"} containing:
#'   \describe{
#'     \item{i}{Integer vector of vertex indices (1-based row indices)}
#'     \item{j}{Integer vector of voxel indices (1-based column indices into
#'       the volume's linear index space, corresponding to sampler$indices)}
#'     \item{x}{Numeric vector of weights}
#'     \item{dims}{Integer vector c(n_vertices, n_voxels) for matrix dimensions}
#'     \item{voxel_indices}{The sampler$indices mapping j values to volume positions}
#'     \item{n_vertices}{Number of surface vertices}
#'     \item{n_voxels}{Number of candidate voxels}
#'     \item{nnz}{Number of non-zero entries}
#'     \item{params}{List of parameters used (sigma, normalize, min_weight, dthresh)}
#'   }
#'
#' @details
#' The output triplets define a sparse matrix `P` where `P[i, j]` is the weight

#' for vertex i from voxel j. The actual volume voxel index is
#' \code{voxel_indices[j]}. To construct a dgCMatrix in R:
#'
#' \code{Matrix::sparseMatrix(i = triplets$i, j = triplets$j, x = triplets$x,
#'                            dims = triplets$dims)}
#'
#' @seealso \code{\link{surface_sampler}}, \code{\link{apply_surface_sampler}}
#'
#' @examples
#' \donttest{
#' # Requires a surface sampler
#' # sampler <- surface_sampler(wm, pial, template_vol)
#' # triplets <- sampler_to_triplets(sampler)
#' }
#'
#' @export
sampler_to_triplets <- function(sampler, sigma = NULL, normalize = TRUE,
                                 min_weight = 1e-10) {
  stopifnot(inherits(sampler, "surface_sampler"))

  # Extract dimensions
  n_vertices <- dim(sampler$nn_index)[1]
  n_voxels <- length(sampler$indices)
  dthresh <- sampler$params$dthresh

  # Default sigma if not provided
  if (is.null(sigma)) {
    sigma <- dthresh / 2
  }

  dists <- as.vector(sampler$nn_dist)
  keep <- which(dists < dthresh)
  # Vertices vary fastest in the cached arrays.
  vertex <- (keep - 1L) %% n_vertices + 1L
  valid_vertices <- tabulate(vertex, n_vertices) > 0

  # sparseMatrix() adds up the weights of a voxel that several samples share.
  weights <- Matrix::sparseMatrix(
    i = vertex, j = as.vector(sampler$nn_index)[keep],
    x = hk(dists[keep], sigma = sigma), dims = c(n_vertices, n_voxels)
  )
  if (normalize) {
    total <- Matrix::rowSums(weights)
    weights@x <- weights@x / ifelse(total > 0, total, 1)[weights@i + 1L]
  }
  x_vec <- weights@x
  i_vec <- weights@i + 1L
  j_vec <- rep(seq_len(n_voxels), diff(weights@p))
  retain <- x_vec >= min_weight
  by_vertex <- order(i_vec[retain], j_vec[retain])
  i_vec <- i_vec[retain][by_vertex]
  j_vec <- j_vec[retain][by_vertex]
  x_vec <- x_vec[retain][by_vertex]

  structure(
    list(
      i = i_vec,
      j = j_vec,
      x = x_vec,
      dims = c(n_vertices, n_voxels),
      voxel_indices = sampler$indices,
      n_vertices = n_vertices,
      n_voxels = n_voxels,
      nnz = length(i_vec),
      coverage = sum(valid_vertices),
      valid_vertices = which(valid_vertices),
      params = list(
        sigma = sigma,
        normalize = normalize,
        min_weight = min_weight,
        dthresh = dthresh,
        sampling = sampler$params$sampling
      )
    ),
    class = "vol2surf_triplets"
  )
}

#' @export
print.vol2surf_triplets <- function(x, ...) {
  cat("vol2surf_triplets object\n")
  cat("------------------------\n")
  cat(sprintf("  Vertices: %d\n", x$n_vertices))
  cat(sprintf("  Voxels:   %d\n", x$n_voxels))

  cat(sprintf("  Non-zeros: %d (%.1f%% sparse)\n",
              x$nnz, 100 * (1 - x$nnz / (x$n_vertices * x$n_voxels))))
  cat(sprintf("  Coverage: %d/%d vertices (%.1f%%)\n",
              x$coverage, x$n_vertices, 100 * x$coverage / x$n_vertices))
  cat(sprintf("  Avg nnz/row: %.1f\n", x$nnz / max(x$coverage, 1)))
  cat("\nParameters:\n")
  cat(sprintf("  sigma:     %.2f\n", x$params$sigma))
  cat(sprintf("  normalize: %s\n", x$params$normalize))
  cat(sprintf("  dthresh:   %.2f\n", x$params$dthresh))
  cat(sprintf("  sampling:  %s\n", x$params$sampling))
  invisible(x)
}
