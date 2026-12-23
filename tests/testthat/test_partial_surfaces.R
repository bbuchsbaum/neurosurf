# Surfaces whose `indices` are a permuted subset of the vertices.

# Two triangles joined by nothing: {1,2,3} and {4,5,6}; plus {7,8,9}, which
# shares vertex 6 with the second.
islands <- function() {
  verts <- cbind(c(0, 1, 0, 9, 10, 9, 9, 10, 11), c(0, 0, 1, 0, 0, 1, 3, 3, 2), 0)
  SurfaceGeometry(verts, rbind(0:2, 3:5, 6:8, c(5L, 6L, 7L)), "lh")
}

test_that("conn_comp follows vertex ids, not data positions", {
  geom <- islands()
  ids <- c(9L, 3L, 5L, 4L, 1L, 7L)
  vals <- c(5, 5, 0, 5, 5, -5)
  comps <- conn_comp(NeuroSurface(geom, ids, vals), c(-1, 1))
  # Suprathreshold vertices: 1-3 joined; 7-9 joined; 4 alone.
  expect_equal(comps$size@data, c(2, 2, 0, 1, 2, 2))
  expect_identical(indices(comps$size), ids)
  memb <- comps$index@data
  expect_equal(memb[c(2, 5)], c(1, 1))
  expect_equal(memb[1], memb[6])
  expect_length(unique(memb[vals != 0]), 3L)
  expect_equal(memb[3], 0)
})

test_that("partial and complete surfaces give the same components", {
  geom <- suppressMessages(load_fsaverage_std8("white")$lh)
  n <- length(nodes(geom))
  set.seed(4)
  ids <- sample(n, 400)
  vals <- numeric(n)
  vals[ids] <- rnorm(400)
  full <- conn_comp(NeuroSurface(geom, seq_len(n), vals), c(-0.7, 0.7))
  part <- conn_comp(NeuroSurface(geom, ids, vals[ids]), c(-0.7, 0.7))
  expect_equal(part$size@data, full$size@data[ids])
  expect_equal(part$index@data, full$index@data[ids])

  vec <- NeuroSurfaceVector(geom, ids, cbind(0, vals))
  expect_equal(conn_comp(vec, c(-0.7, 0.7), index = 2)$size@data, part$size@data)
  expect_equal(cluster_threshold(vec, c(-0.7, 0.7), size = 3, index = 2)@data,
               ifelse(part$size@data >= 3, vals[ids], 0))
})

test_that("missing values are not suprathreshold and stay missing", {
  geom <- islands()
  # Vertex 6 is the only bridge between 4-5 and 7-9.
  s <- NeuroSurface(geom, 1:9, c(5, 5, NA, 5, 5, NA, 5, 5, 0))
  comps <- conn_comp(s, c(-Inf, 1))
  expect_equal(comps$size@data, c(2, 2, 0, 2, 2, 0, 2, 2, 0))
  kept <- cluster_threshold(s, c(-Inf, 1), size = 3)
  expect_equal(kept@data, c(0, 0, NA, 0, 0, NA, 0, 0, 0))
})

test_that("cluster_threshold zeroes subthreshold values at any size", {
  s <- NeuroSurface(islands(), 1:9, c(5, 0.5, 0, 0, 0, 0, 0, 0, 0.2))
  expect_equal(cluster_threshold(s, c(-Inf, 1), size = 0)@data, c(5, rep(0, 8)))
  expect_error(conn_comp(s, 1), "two numbers")
})

test_that("series() on a partial NeuroSurface looks up vertices", {
  s <- NeuroSurface(islands(), c(8L, 2L, 5L), c(80, 20, 50))
  expect_equal(series(s, c(2, 5, 8)), matrix(c(20, 50, 80), 1))
  expect_equal(series(s, 1L), matrix(NA_real_, 1, 1))
  expect_error(series(s, 10), "outside the geometry")
})

test_that("show() summarises the data of a partial NeuroSurface", {
  s <- NeuroSurface(islands(), c(8L, 2L, 5L), c(80, 20, 50))
  out <- gsub("\033\\[[0-9;]*m", "", paste(capture.output(show(s)), collapse = "\n"))
  expect_match(out, "Min: *20")
  expect_match(out, "Median: *50")
  expect_match(out, "Max: *80")
})

test_that("show() aligns its values and names the hemisphere", {
  plain <- function(x) gsub("\033\\[[0-9;]*m", "", capture.output(show(x)))
  geom <- islands()
  geom@hemi <- "rh"
  for (x in list(NeuroSurface(geom, 1:9, 1:9 + 0),
                 NeuroSurfaceVector(geom, 1:9, matrix(1:18 + 0, 9)))) {
    out <- plain(x)
    rows <- grep("Hemisphere:|Vertices", out, value = TRUE)
    expect_length(rows, 3)
    # Every value starts in the same column, after at least one space.
    expect_length(unique(regexpr("[^ ]+$", rows)), 1)
    expect_match(rows[1], "Hemisphere: +right$")
    expect_match(rows[3], "Vertices w/ Data: +9$")
  }
  expect_true(any(grepl("Hemisphere: +right$", plain(geom))))
})

test_that("[ on a NeuroSurfaceVector honours drop", {
  mat <- matrix(1:27 + 0, 9, 3)
  v <- NeuroSurfaceVector(islands(), 1:9, mat)
  expect_equal(as.matrix(v[c(4, 2), 3, drop = FALSE]), mat[c(4, 2), 3, drop = FALSE])
  expect_equal(as.matrix(v[, 2, drop = FALSE]), mat[, 2, drop = FALSE])
  expect_equal(as.matrix(v[5, , drop = FALSE]), mat[5, , drop = FALSE])
  expect_equal(v[, 2], mat[, 2])
})

test_that("map_values uses the names of a list as keys", {
  s <- NeuroSurface(islands(), 1:4, c(7, 5, 9, 7))
  expect_equal(map_values(s, list("5" = 1, "7" = 2))@data, c(2, 1, 0, 2))
  s <- NeuroSurface(islands(), 1:4, c(0, 2, NA, 1))
  expect_equal(map_values(s, list(10, 20))@data, c(0, 20, 0, 10))
  expect_error(map_values(s, list(a = 1)), "numeric data values")
  expect_error(map_values(s, list(1:2, 3)), "single values")
})

test_that("SurfaceSet geometries work with coords() and series_roi()", {
  geom <- islands()
  moved <- SurfaceGeometry(coords(geom) + 1, faces(geom) - 1L, "lh")
  set <- surface_set(white = geom, pial = moved, default_label = "pial")
  v <- NeuroSurfaceVector(set, 1:9, matrix(1:18 + 0, 9, 2))
  expect_equal(coords(set), coords(moved))
  expect_equal(coords(v), coords(moved))
  roi <- series_roi(v, c(4, 2))
  expect_equal(roi@data, rbind(c(4, 2), c(13, 11)))
  expect_equal(roi@coords, coords(moved)[c(4, 2), ])
  expect_equal(series_roi(v, ROISurface(moved, c(4, 2), c(1, 1)))@data, roi@data)
})

test_that("surface_set rejects a contradictory hemisphere", {
  expect_error(surface_set(white = islands(), hemi = "rh"), "must match the hemisphere")
  expect_s4_class(surface_set(white = islands(), hemi = "left"), "SurfaceSet")
})
