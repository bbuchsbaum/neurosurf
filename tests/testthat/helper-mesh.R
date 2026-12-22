# n x m unit grid in the plane z = 0; vertex (x, y) has index x + n * y + 1.
grid_geometry <- function(n, m = n, h = 1) {
  v <- cbind(as.matrix(expand.grid(seq_len(n) - 1, seq_len(m) - 1)) * h, 0)
  dimnames(v) <- NULL
  id <- function(i, j) i + n * j
  f <- do.call(rbind, lapply(seq_len(m - 1) - 1, function(j) {
    i <- seq_len(n - 1) - 1
    rbind(cbind(id(i, j), id(i + 1, j), id(i + 1, j + 1)),
          cbind(id(i, j), id(i + 1, j + 1), id(i, j + 1)))
  }))
  SurfaceGeometry(v, f, "lh")
}

# Icosphere of the given radius and centre.
sphere_geometry <- function(subdivision, radius = 1, center = c(0, 0, 0)) {
  s <- Rvcg::vcgSphere(subdivision)
  v <- t(s$vb[1:3, ])
  v <- radius * v / sqrt(rowSums(v^2))
  SurfaceGeometry(sweep(v, 2, center, "+"), t(s$it) - 1, "lh")
}

# All-pairs geodesic distances computed by igraph, independent of our search.
brute_geodesic <- function(geom) {
  g <- graph(geom)
  igraph::distances(g, weights = igraph::E(g)$dist)
}

labeled_surface <- function(geom, labels) {
  k <- length(unique(labels))
  new("LabeledNeuroSurface", geometry = geom, indices = seq_along(labels),
      data = labels, labels = LETTERS[seq_len(k)],
      cols = grDevices::rainbow(k))
}
