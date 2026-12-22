# find_all_neighbors, smooth, neighbor_graph, searchlights and SurfaceDisk
# checked against brute-force distances.

noisy_sphere <- function() {
  geom <- sphere_geometry(2, 10)
  set.seed(11)
  SurfaceGeometry(coords(geom) + rnorm(3 * nrow(coords(geom)), 0, 0.5),
                  faces(geom) - 1, "lh")
}

test_that("find_all_neighbors matches brute force for every metric", {
  geom <- noisy_sphere()
  w <- igraph::E(graph(geom))$dist
  D <- list(geodesic = brute_geodesic(geom),
            euclidean = as.matrix(dist(coords(geom))))
  D <- lapply(D, unname)
  n <- nrow(coords(geom))
  for (metric in names(D)) for (radius in c(0.01, 4, 9, 100)) {
    nb <- find_all_neighbors(geom, radius, w, distance_type = metric)
    expect_length(nb, n)
    for (v in c(1, 50, n)) {
      expect_equal(nb[[v]][1, ], c(i = v, j = v, d = 0))
      expect_setequal(nb[[v]][, "j"], which(D[[metric]][v, ] < radius))
      expect_equal(unname(nb[[v]][, "d"]), D[[metric]][v, nb[[v]][, "j"]])
      expect_false(is.unsorted(nb[[v]][, "d"]))
    }
  }
})

test_that("find_all_neighbors honours nodes, their order and custom weights", {
  geom <- noisy_sphere()
  g <- graph(geom)
  set.seed(3)
  w <- runif(igraph::ecount(g), 0.1, 5)
  D <- igraph::distances(g, weights = w)
  nodes <- c(90, 3, 41)
  nb <- find_all_neighbors(geom, 3, w, nodes = nodes, distance_type = "geodesic")
  expect_equal(vapply(nb, function(m) m[1, "i"], 1), nodes)
  for (k in seq_along(nodes)) {
    expect_setequal(nb[[k]][, "j"], which(D[nodes[k], ] < 3))
  }
  expect_error(find_all_neighbors(geom, 3, -w, distance_type = "geodesic"),
               "positive")
  w[1] <- -1
  expect_error(find_all_neighbors(geom, 3, w, distance_type = "geodesic"),
               "non-negative")
})

test_that("find_all_neighbors includes coincident vertices", {
  v <- rbind(c(0, 0, 0), c(1, 0, 0), c(0, 1, 0), c(0, 0, 0), c(1, 0, 0), c(0, 1, 0))
  geom <- SurfaceGeometry(v, rbind(0:2, 3:5), "lh")
  w <- igraph::E(graph(geom))$dist
  nb <- find_all_neighbors(geom, 0.5, w, nodes = 1)[[1]]
  expect_equal(nb[, "j"], c(1, 4))
})

test_that("spherical distance is analytic, also off-centre and in a nodeset", {
  for (center in list(c(0, 0, 0), c(5, -3, 30))) {
    geom <- sphere_geometry(3, 10, center)
    unit <- sweep(coords(geom), 2, center) / 10
    D <- 10 * acos(pmin(pmax(tcrossprod(unit), -1), 1))
    w <- igraph::E(graph(geom))$dist
    nb <- find_all_neighbors(geom, 3, w, distance_type = "spherical")
    expect_equal(lengths(nb) / 3, unname(rowSums(D < 3)))
    expect_equal(nb[[7]][, "d"], D[7, nb[[7]][, "j"]], tolerance = 1e-6)

    cap <- which(unit[, 3] > 0.8)
    sl <- SurfaceSearchlight(geom, 3, nodeset = cap,
                             distance_type = "spherical", as_deflist = TRUE)
    for (k in seq_along(cap)) {
      expect_setequal(as.integer(sl[[k]]), cap[D[cap[k], cap] < 3])
    }
  }
})

test_that("neighbor_graph keeps every mesh vertex and exact distances", {
  geom <- grid_geometry(6)
  D <- brute_geodesic(geom)
  ng <- neighbor_graph(geom, radius = 1.1)
  A <- as.matrix(igraph::as_adjacency_matrix(ng))
  expect_equal(unname(A), unname((D < 1.1) * 1))
  sub <- neighbor_graph(geom, radius = 1.1, nodes = 1:3)
  expect_equal(igraph::vcount(sub), 36)
  expect_equal(igraph::ecount(sub), sum(D[1:3, ] < 1.1))
})

test_that("smooth averages by vertex id for full, permuted and partial data", {
  geom <- grid_geometry(6)
  D <- brute_geodesic(geom)
  set.seed(1)
  x <- rnorm(36)
  expected <- vapply(1:36, function(v) mean(x[D[v, ] < 1.1]), 1)

  expect_equal(smooth(NeuroSurface(geom, 1:36, x), 1.1)@data, expected)

  perm <- sample(36)
  sm <- smooth(NeuroSurface(geom, perm, x[perm]), 1.1)
  expect_equal(sm@indices, perm)
  expect_equal(sm@data, expected[perm])

  # Only the row y = 1 has data.
  part <- NeuroSurface(geom, 7:12, 100 * (1:6))
  expect_equal(smooth(part, 1.1)@data, c(150, 200, 300, 400, 500, 550))
  expect_equal(smooth(part, 0.5)@data, part@data)
})

test_that("smooth propagates missing values but skips absent vertices", {
  geom <- grid_geometry(6)
  part <- NeuroSurface(geom, 7:12, c(NA, 2, 3, 4, 5, 6))
  expect_equal(smooth(part, 1.1)@data, c(NA, NA, 3, 4, 5, 5.5))
})

test_that("searchlights keep nodeset order and return true neighbours", {
  geom <- grid_geometry(6)
  D <- as.matrix(dist(coords(geom)))
  nodeset <- c(20, 8, 14, 2, 15, 9, 21)
  sl <- SurfaceSearchlight(geom, 1.1, nodeset = nodeset)
  for (v in nodeset) {
    region <- sl$nextElem()
    expect_equal(attr(region, "center"), v)
    expect_equal(as.integer(region)[1], v)
    expect_setequal(as.integer(region), nodeset[D[v, nodeset] < 1.1])
  }
  expect_error(sl$nextElem(), "StopIteration")

  set.seed(5)
  random <- RandomSurfaceSearchlight(geom, 1.1, nodeset = nodeset,
                                     as_deflist = TRUE,
                                     distance_type = "euclidean")
  centers <- integer()
  for (k in seq_along(nodeset)) {
    v <- attr(random[[k]], "center")
    centers <- c(centers, v)
    expect_setequal(as.integer(random[[k]]), nodeset[D[v, nodeset] < 1.1])
  }
  expect_setequal(centers, nodeset)

  expect_error(SurfaceSearchlight(geom, 1, nodeset = c(1, 1, 2)), "duplicates")
  expect_error(SurfaceSearchlight(geom, 1, nodeset = c(1, 99)), "outside")
})

test_that("geodesic searchlights do not leave the nodeset", {
  geom <- grid_geometry(5)
  # Two ends of row y = 0 joined only through vertices that are left out.
  nodeset <- c(5, 4, 2, 1)
  sl <- SurfaceSearchlight(geom, 10, nodeset = nodeset,
                           distance_type = "geodesic", as_deflist = TRUE)
  expect_setequal(as.integer(sl[[1]]), c(4, 5))
  expect_setequal(as.integer(sl[[4]]), c(1, 2))
})

test_that("SurfaceDisk and findNeighbors are complete on an uneven mesh", {
  # Fine spacing near the origin, coarse elsewhere: the mean edge length says
  # nothing about how many edges fit in the radius.
  h <- c(seq(0, 2, 0.1), 3:20)
  n <- length(h)
  base <- grid_geometry(n)
  xy <- coords(base)
  geom <- SurfaceGeometry(cbind(h[xy[, 1] + 1], h[xy[, 2] + 1], 0),
                          faces(base) - 1, "lh")
  g <- graph(geom)
  w <- igraph::E(g)$dist
  expected <- which(igraph::distances(g, 1, weights = w)[1, ] < 1.75)

  disk <- SurfaceDisk(geom, 1, 1.75)
  expect_setequal(indices(disk), expected)
  found <- neurosurf:::findNeighbors(g, 1, 1.75, w)
  expect_setequal(found, setdiff(expected, 1))

  near <- as.integer(igraph::ego(g, 2, 1)[[1]])
  expect_setequal(indices(SurfaceDisk(geom, 1, 1.75, max_order = 2)),
                  intersect(expected, near))
})

test_that("SurfaceDisk returns the data of data surfaces", {
  geom <- grid_geometry(6)
  value <- function(v) 10 * v
  inside <- c(8, 2, 7, 9, 14)

  perm <- 36:1
  disk <- SurfaceDisk(NeuroSurface(geom, perm, value(perm)), 8, 1.1)
  expect_s4_class(disk, "ROISurfaceVector")
  expect_setequal(indices(disk), inside)
  expect_equal(as.numeric(disk@data), value(indices(disk)))

  part <- c(14, 9, 8, 30)
  # NeuroSurfaceVector rows are vertex ids, zero-filled outside `indices`.
  mat <- matrix(0, 36, 2)
  mat[part, ] <- cbind(value(part), -value(part))
  disk <- SurfaceDisk(NeuroSurfaceVector(geom, part, mat), 8, 1.1)
  expect_setequal(indices(disk), c(8, 9, 14))
  expect_equal(unname(as.matrix(disk@data)),
               rbind(value(indices(disk)), -value(indices(disk))))

  expect_error(SurfaceDisk(NeuroSurface(geom, 36, 1), 1, 1.1), "no data")
})
