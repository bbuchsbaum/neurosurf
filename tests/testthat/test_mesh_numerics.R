# Regression tests for geometry, geodesic, boundary, alignment and arithmetic
# results, each checked against an analytic or brute-force value.

test_that("smoothing a geometry updates its graph", {
  geom <- sphere_geometry(3, 10)
  set.seed(1)
  geom <- SurfaceGeometry(coords(geom) + rnorm(3 * 642, 0, 0.4),
                          faces(geom) - 1, "rh", label = "white",
                          surf_to_world = diag(c(2, 2, 2, 1)))
  sm <- smooth(geom, type = "laplace", iteration = 20)
  fresh <- SurfaceGeometry(coords(sm), faces(sm) - 1, "rh")
  expect_equal(igraph::E(graph(sm))$dist, igraph::E(graph(fresh))$dist)
  expect_equal(unname(coords(graph(sm))), unname(coords(sm)))
  expect_equal(geodesic_distances(sm, 1, 600), geodesic_distances(fresh, 1, 600))
  expect_equal(sm@hemi, "rh")
  expect_equal(sm@label, "white")
  expect_equal(surf_to_world(sm), diag(c(2, 2, 2, 1)))
})

test_that("remeshSurface keeps the label and surf_to_world", {
  m <- diag(4)
  m[1:3, 4] <- c(5, 6, 7)
  s <- sphere_geometry(3, 10)
  geom <- SurfaceGeometry(coords(s), faces(s) - 1, "rh", "pial", m)
  capture.output(r <- remeshSurface(geom, voxel_size = 2))
  expect_equal(r@label, "pial")
  expect_equal(r@hemi, "rh")
  expect_equal(surf_to_world(r), m)
})

test_that("vertices that belong to no face are kept wherever they are", {
  g <- grid_geometry(3)
  lone <- c(50, 50, 50)
  last <- SurfaceGeometry(rbind(coords(g), lone), faces(g) - 1, "lh")
  first <- SurfaceGeometry(rbind(lone, coords(g)), faces(g), "lh")
  expect_equal(igraph::vcount(graph(last)), 10)
  expect_equal(igraph::degree(graph(last))[10], 0)
  expect_equal(unname(coords(graph(last))[10, ]), lone)
  expect_equal(sort(igraph::E(graph(last))$dist),
               sort(igraph::E(graph(first))$dist))
})

test_that("laplacian matches its definition", {
  geom <- grid_geometry(4)
  g <- graph(geom)
  n <- igraph::vcount(g)
  set.seed(2)
  w <- runif(igraph::ecount(g), 1, 3)
  e <- igraph::as_edgelist(g)
  for (weights in list(NULL, w)) {
    A <- matrix(0, n, n)
    A[e] <- if (is.null(weights)) 1 else weights
    A <- A + t(A)
    d <- rowSums(A)
    plain <- if (is.null(weights)) laplacian(geom) else laplacian(geom, weights = w)
    norm <- if (is.null(weights)) {
      laplacian(geom, normalized = TRUE)
    } else {
      laplacian(geom, normalized = TRUE, weights = w)
    }
    expect_s4_class(plain, "dgCMatrix")
    expect_s4_class(norm, "dgCMatrix")
    expect_equal(unname(as.matrix(plain)), diag(d) - A)
    expect_equal(unname(as.matrix(norm)), diag(n) - A / sqrt(outer(d, d)))
  }
  expect_equal(laplacian(geom, normalized = FALSE), laplacian(geom))

  # An isolated vertex has a zero row, not NaN.
  lone <- SurfaceGeometry(rbind(coords(geom), c(9, 9, 9)), faces(geom) - 1, "lh")
  expect_equal(unname(as.matrix(laplacian(lone, normalized = TRUE))[n + 1, ]),
               rep(0, n + 1))
  expect_error(laplacian(geom, weights = 1:2), "per edge")
})

test_that("the geodesic cache distinguishes weights and topology", {
  geom <- grid_geometry(6)
  w <- seq(1, 2, length.out = igraph::ecount(graph(geom)))
  clear_geodesic_cache()
  on.exit(clear_geodesic_cache())
  # rev(w) has the same length, range, mean and sd as w.
  forward <- geodesic_distance_matrix(geom, 1:5, weights = w, mode = "sparse")
  for (mode in c("sparse", "dense")) {
    geodesic_distance_matrix(geom, 1:5, weights = w, mode = mode)
    expect_equal(
      geodesic_distance_matrix(geom, 1:5, weights = rev(w), mode = mode),
      geodesic_distance_matrix(geom, 1:5, weights = rev(w), mode = mode,
                               cache = FALSE)
    )
  }

  set.seed(1)
  p <- sample(36)
  shuffled <- SurfaceGeometry(coords(geom)[p, ],
                              matrix(match(faces(geom), p), ncol = 3) - 1, "rh")
  for (mode in c("sparse", "dense")) {
    geodesic_distance_matrix(geom, 1:4, mode = mode)
    expect_equal(unname(as.matrix(geodesic_distance_matrix(shuffled, 1:4, mode = mode))),
                 unname(brute_geodesic(shuffled)[1:4, 1:4]))
  }
})

test_that("the geodesic cache is bounded and drops the oldest entry", {
  clear_geodesic_cache()
  on.exit(clear_geodesic_cache())
  set <- neurosurf:::.geodesic_cache_set
  get <- neurosurf:::.geodesic_cache_get
  value <- numeric(1000)
  limit <- 2.5 * as.numeric(object.size(value))
  for (key in c("a", "b", "c")) set(key, value, limit)
  expect_null(get("a"))
  expect_equal(get("b"), value)
  expect_equal(get("c"), value)
  expect_false(set("d", numeric(1e5), limit))
  expect_null(get("d"))
})

test_that("unreachable vertices are never reported at distance zero", {
  g <- grid_geometry(3)
  two <- SurfaceGeometry(rbind(coords(g), coords(g) + 100),
                         rbind(faces(g) - 1, faces(g) + 8), "lh")
  clear_geodesic_cache()
  default <- geodesic_distance_matrix(two)
  expect_true(is.matrix(default))
  expect_equal(unname(default), unname(brute_geodesic(two)))
  expect_equal(default[1, 10], Inf)
  expect_error(geodesic_distance_matrix(two, mode = "sparse"), "not connected")

  sparse <- geodesic_distance_matrix(two, 1:9, mode = "sparse")
  expect_s4_class(sparse, "dgCMatrix")
  expect_true(validObject(sparse))
  expect_equal(unname(as.matrix(sparse)), unname(default[1:9, 1:9]))
})

test_that("geodesic_distance_matrix handles chunks and repeated targets", {
  geom <- grid_geometry(5)
  D <- unname(brute_geodesic(geom))
  targets <- c(3, 3, 25, 1)
  for (mode in c("dense", "sparse")) {
    d <- geodesic_distance_matrix(geom, 7:1, targets, mode = mode, chunk_size = 3)
    expect_equal(unname(as.matrix(d)), D[7:1, targets])
  }
})

test_that("the euclidean parcel centroid is nearest to the centre of mass", {
  geom <- grid_geometry(7, 21)
  cent <- parcel_geodesic_centroid(labeled_surface(geom, rep(1, 147)),
                                   method = "euclidean")
  expect_equal(unlist(cent[, c("x", "y", "z")], use.names = FALSE), c(3, 10, 0))
  expect_equal(cent$centroid_vertex, 3 + 7 * 10 + 1)
})

# Boundaries ------------------------------------------------------------------

edge_key <- function(a, b) paste(pmin(a, b), pmax(a, b))

boundary_edges <- function(f, labels) {
  l <- matrix(labels[f], ncol = 3)
  mixed <- l[, 1] != l[, 2] | l[, 2] != l[, 3]
  e <- rbind(f[mixed, 1:2], f[mixed, 2:3], f[mixed, c(3, 1)])
  e <- e[labels[e[, 1]] == labels[e[, 2]], , drop = FALSE]
  unique(edge_key(e[, 1], e[, 2]))
}

traced_edges <- function(b) {
  unlist(lapply(b$boundary_verts, function(v) edge_key(v[-length(v)], v[-1])))
}

expect_exact_tracing <- function(geom, labels) {
  b <- find_roi_boundaries(coords(geom), faces(geom), labels, "edge_vertices")
  traced <- traced_edges(b)
  expect_setequal(traced, boundary_edges(faces(geom), labels))
  expect_equal(anyDuplicated(traced), 0)
  for (k in seq_along(b$boundary)) {
    v <- b$boundary_verts[[k]]
    expect_equal(b$boundary[[k]], coords(geom)[v, , drop = FALSE])
    expect_equal(unique(labels[v]), b$boundary_roi_id[k])
    expect_equal(v[1] == v[length(v)], b$closed[k])
  }
  expect_equal(b$roi_components,
               tabulate(match(b$boundary_roi_id, sort(unique(labels))),
                        length(unique(labels))))
  invisible(b)
}

test_that("edge_vertices traces every boundary edge once on closed meshes", {
  geom <- sphere_geometry(3, 10)
  cap <- ifelse(coords(geom)[, 3] > 3, 1L, 2L)
  b <- expect_exact_tracing(geom, cap)
  expect_equal(b$boundary_roi_id, c(1, 2))
  expect_true(all(b$closed))

  set.seed(4)
  expect_exact_tracing(geom, sample(1:3, 642, replace = TRUE))
})

test_that("edge_vertices traces open chains at a mesh rim and along spurs", {
  geom <- grid_geometry(9)
  xy <- coords(geom)
  strips <- ifelse(xy[, 1] < 4, 1L, 2L)
  b <- expect_exact_tracing(geom, strips)
  expect_equal(b$boundary_roi_id, c(1, 2))
  expect_false(any(b$closed))
  expect_equal(lengths(b$boundary_verts), c(9, 9))

  # A one-vertex-wide spur attached to a 3 x 3 block.
  blob <- xy[, 1] %in% 1:3 & xy[, 2] %in% 1:3
  spur <- xy[, 1] %in% 4:7 & xy[, 2] == 2
  b <- expect_exact_tracing(geom, ifelse(blob | spur, 1L, 0L))
  roi <- b$boundary_roi_id == 1
  expect_equal(sum(roi & b$closed), 1)
  expect_equal(sum(roi & !b$closed), 1)
})

test_that("edge_vertices separates blobs that touch at one vertex", {
  geom <- grid_geometry(10)
  xy <- coords(geom)
  # Placed so that no mesh diagonal joins them: they share only vertex (4, 4).
  a <- xy[, 1] %in% 1:4 & xy[, 2] %in% 4:7
  b <- xy[, 1] %in% 4:7 & xy[, 2] %in% 1:4
  res <- expect_exact_tracing(geom, ifelse(a | b, 1L, 0L))
  loops <- res$boundary_verts[res$boundary_roi_id == 1 & res$closed]
  outline <- function(x, y) {
    which(xy[, 1] %in% x & xy[, 2] %in% y &
            (xy[, 1] %in% range(x) | xy[, 2] %in% range(y)))
  }
  sets <- lapply(loops, function(v) sort(unique(v)))
  expect_true(list(outline(1:4, 4:7)) %in% sets)
  expect_true(list(outline(4:7, 1:4)) %in% sets)
})

test_that("use_cpp does not change edge_vertices", {
  geom <- sphere_geometry(2, 10)
  cap <- ifelse(coords(geom)[, 3] > 3, 1L, 2L)
  run <- function(flag) {
    find_roi_boundaries(coords(geom), faces(geom), cap, "edge_vertices",
                        use_cpp = flag)
  }
  expect_identical(run(FALSE), run(TRUE))
})

test_that("midpoint roi_components counts connected components", {
  geom <- grid_geometry(9)
  xy <- coords(geom)
  labels <- ifelse(xy[, 1] %in% c(1, 2, 6, 7) & xy[, 2] %in% 2:5, 5L, 3L)
  b <- find_roi_boundaries(xy, faces(geom), labels)
  expect_equal(b$roi_components, c(1, 2))
  expect_equal(find_roi_boundaries(xy, faces(geom), rep(1, 81))$roi_components, 1)
})

test_that("findBoundaries follows indices, not storage order", {
  geom <- grid_geometry(6)
  labels <- rep(1:2, each = 18)
  set.seed(9)
  p <- sample(36)
  for (method in c("midpoint", "faces", "edge_vertices", "smooth")) {
    expect_equal(findBoundaries(NeuroSurface(geom, p, labels[p]), method),
                 findBoundaries(NeuroSurface(geom, 1:36, labels), method))
  }
})

# Volume alignment ------------------------------------------------------------

test_that("SDF alignment uses world coordinates across unequal grids", {
  ellipsoid <- function(xyz) sqrt(drop((xyz %*% diag(1 / c(30, 20, 25)))^2 %*% rep(1, 3)))
  volume <- function(n, spacing, fun) {
    sp <- neuroim2::NeuroSpace(rep(n, 3), rep(spacing, 3),
                               rep(-spacing * (n - 1) / 2, 3))
    xyz <- neuroim2::grid_to_coord(sp, as.matrix(expand.grid(1:n, 1:n, 1:n)))
    neuroim2::NeuroVol(array(fun(ellipsoid(xyz)), rep(n, 3)), sp)
  }
  vol <- volume(25L, 3, function(r) as.numeric(r <= 1))
  sdf <- volume(41L, 2, function(r) 25 * (r - 1))

  hull <- neurosurf:::compute_hull_world(vol, thresh = 0.5)
  expect_equal(colMeans(hull), c(0, 0, 0), tolerance = 1e-8)
  fit <- neurosurf:::estimate_sdf_rigid(hull, sdf)
  expect_lt(max(abs(fit$par[1:3])), 0.1)
})

test_that("the SDF is sampled up to and including the last plane", {
  n <- 4L
  g <- as.matrix(expand.grid(0:3, 0:3, 0:3))
  sdf <- as.numeric(g %*% c(1, 10, 100))
  at <- function(p) {
    neurosurf:::estimate_sdf_rigid_cpp(matrix(p, 1), sdf, rep(n, 3), diag(4),
                                       numeric(6), 1e4, "BFGS")
  }
  # A single point at which the linear field is already zero stays put.
  expect_equal(at(c(0, 0, 0))$value, 0)
  # The far corner is inside the grid, so its value is the field's, not the
  # outside penalty squared.
  expect_lte(at(c(3, 3, 3))$value, 333^2)
})

# Arithmetic ------------------------------------------------------------------

test_that("numeric operands must be scalar or match the data", {
  geom <- grid_geometry(3)
  x <- as.numeric(1:9)
  s <- NeuroSurface(geom, 9:1, x)
  v <- NeuroSurfaceVector(geom, 9:1, cbind(x, -x))
  by_vertex <- 11:19

  expect_equal((s + by_vertex)@data, x + by_vertex)
  expect_equal((by_vertex - s)@data, by_vertex - x)
  expect_equal(unname(as.matrix((v * by_vertex)@data)),
               unname(cbind(x, -x) * by_vertex))
  expect_equal(unname(as.matrix((by_vertex > v)@data)),
               unname((by_vertex > cbind(x, -x)) * 1))

  for (bad in list(numeric(0), c(0, 10), 1:3, 1:10)) {
    expect_error(s + bad, "one value per vertex")
    expect_error(bad * s, "one value per vertex")
    expect_error(s > bad, "one value per vertex")
    expect_error(bad > s, "one value per vertex")
    expect_error(v + bad, "one value per vertex")
    expect_error(bad - v, "one value per vertex")
    expect_error(v > bad, "one value per vertex")
    expect_error(bad > v, "one value per vertex")
  }
})

test_that("numeric can be the left operand of a comparison", {
  geom <- grid_geometry(3)
  s <- NeuroSurface(geom, 9:1, c(1:8, NA))
  expect_s4_class(5 > s, "NeuroSurface")
  expect_equal((5 > s)@data, as.numeric(5 > s@data))
  expect_equal((5 > s)@indices, 9:1)
  expect_equal((5 <= s)@data, (s >= 5)@data)
})

test_that("NeuroSurface and NeuroSurfaceVector combine by vertex id", {
  geom <- grid_geometry(3)
  full <- cbind(1:9, 11:19)
  p <- c(4, 9, 1, 2, 3, 8, 7, 5, 6)
  s <- NeuroSurface(geom, p, 100 * p)
  v <- NeuroSurfaceVector(geom, p, full)
  expect_equal(unname(as.matrix((s - v)@data)), 100 * (1:9) - full)
  expect_equal(unname(as.matrix((v / s)@data)), full / (100 * (1:9)))

  part <- c(7, 2)
  masked <- matrix(0, 9, 2)
  masked[part, ] <- full[part, ]
  s <- NeuroSurface(geom, part, 100 * part)
  v <- NeuroSurfaceVector(geom, part, masked)
  res <- v / s
  expect_equal(indices(res), part)
  expected <- masked
  expected[part, ] <- full[part, ] / (100 * part)
  expect_equal(unname(as.matrix(res@data)), expected)
})

test_that("unlabelled vertices are outside every ROI", {
  # 5 x 5 grid: ROI 1 on the left, ROI 2 on the right, the middle unlabelled.
  id <- function(i, j) (j - 1L) * 5L + i
  q <- expand.grid(i = 1:4, j = 1:4)
  tri <- rbind(cbind(id(q$i, q$j), id(q$i + 1L, q$j), id(q$i, q$j + 1L)),
               cbind(id(q$i + 1L, q$j), id(q$i + 1L, q$j + 1L), id(q$i, q$j + 1L)))
  xyz <- cbind(rep(1:5, 5), rep(1:5, each = 5), 0)
  roi <- rep(c(1L, 1L, NA, 2L, 2L), 5)
  coded <- replace(roi, is.na(roi), 9L)

  mid <- find_roi_boundaries(xyz, tri, roi, "midpoint")
  expect_equal(mid$roi_components, c(1L, 1L))
  # Same lines as when the gap has a label of its own.
  expect_equal(mid$boundary, find_roi_boundaries(xyz, tri, coded, "midpoint")$boundary)
  expect_true(all(mid$boundary_roi_id %in% c(1L, 2L, NA)))

  edges <- find_roi_boundaries(xyz, tri, roi, "edge_vertices")
  full <- find_roi_boundaries(xyz, tri, coded, "edge_vertices")
  expect_equal(edges$boundary_verts, full$boundary_verts[full$boundary_roi_id != 9L])
  expect_equal(length(edges$roi_components), 2L)
  expect_setequal(edges$boundary_roi_id, 1:2)

  flags <- find_roi_boundaries(xyz, tri, roi, "faces")$boundary
  expect_equal(flags, find_roi_boundaries(xyz, tri, coded, "faces")$boundary)
})
