# NiBabel fixtures from neuroim2's dense CIFTI reader tests. Expected values
# below are in mesh-node order, independent of neuroim2's scatter operation.
cifti_mesh <- function(hemi, n = 6L) {
  angle <- seq(0, 2 * pi, length.out = n + 1L)[seq_len(n)]
  vertices <- cbind(cos(angle), sin(angle), 0)
  faces <- cbind(0L, seq_len(n - 2L), seq_len(n - 2L) + 1L)
  SurfaceGeometry(vertices, faces, hemi)
}

cifti_fixture <- function(name) {
  neuroim2::read_cifti(test_path("fixtures", "cifti", name))
}

test_that("scalar maps preserve sparse node indices, names and map selections", {
  x <- cifti_fixture("two-map.dscalar.nii")
  mesh <- cifti_mesh("L")
  surface <- as_surface_vector(x, "left", mesh)
  expected <- cbind(
    "first & map" = c(NA, 22, NA, NA, 21, NA),
    "second map" = c(NA, 42, NA, NA, 41, NA)
  )

  expect_s4_class(surface, "NeuroSurfaceVector")
  expect_identical(geometry(surface), mesh)
  expect_identical(indices(surface), c(5L, 2L))
  expect_equal(as.matrix(surface), expected)
  for (maps in list(2L, c(2L, 1L, 2L))) {
    selected <- as_surface_vector(x, "lh", mesh, maps)
    expect_equal(as.matrix(selected), expected[, maps, drop = FALSE])
    expect_identical(indices(selected), indices(surface))
  }
  empty <- as_surface_vector(x, "left", mesh, integer())
  expect_identical(dim(as.matrix(empty)), c(6L, 0L))
  expect_identical(indices(empty), indices(surface))
})

test_that("both series layouts retain measured zeroes and unsampled nodes", {
  # File vertices 3, 0, 5 are mesh rows 4, 1, 6 in this right hemisphere.
  expected <- cbind(c(15, NA, NA, 14, NA, 16), c(1, NA, NA, 0, NA, 2))
  for (file in c("series.dtseries.nii", "reversed.dtseries.nii")) {
    x <- cifti_fixture(file)
    surface <- as_surface_vector(x, "rh", cifti_mesh("R"), maps = c(3L, 1L))
    expect_identical(indices(surface), c(4L, 1L, 6L))
    expect_equal(as.matrix(surface), expected)
  }
})

test_that("zero-valued label keys retain their sampled vertex", {
  labels <- cifti_fixture("labels.dlabel.nii")
  surface <- as_surface_vector(labels, "left", cifti_mesh("lh"), maps = 1L)
  expect_identical(indices(surface), c(5L, 2L))
  expect_equal(surface[[1L]], c(NA, -3, NA, NA, 0, NA))
})

test_that("incompatible hemisphere and vertex count fail independently", {
  x <- cifti_fixture("two-map.dscalar.nii")
  expect_error(as_surface_vector(x, "left", cifti_mesh("R")), "does not match")
  expect_error(as_surface_vector(x, "right", cifti_mesh("L")), "does not match")
  expect_error(as_surface_vector(x, "left", cifti_mesh("both")), "mesh@hemi")
  expect_error(as_surface_vector(x, "left", cifti_mesh("lh", 5L)), "vertex count")
})

test_that("qualified cortical names and unspecified mesh sides are supported", {
  x <- cifti_fixture("two-map.dscalar.nii")
  for (hemi in c("CortexLeft", "CIFTI_STRUCTURE_CORTEX_LEFT", "unknown")) {
    surface <- as_surface_vector(x, "L", cifti_mesh(hemi), maps = 1L)
    expect_identical(indices(surface), c(5L, 2L))
  }
  expect_error(as_surface_vector(x, "unknown", cifti_mesh("lh")), "hemi")
})
