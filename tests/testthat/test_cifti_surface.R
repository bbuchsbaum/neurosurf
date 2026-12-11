# NiBabel fixtures from neuroim2's dense CIFTI reader tests. Expected values
# below are in mesh-node order, independent of neuroim2's scatter operation.
cifti_mesh <- function(hemi, n = 6L) {
  angle <- seq(0, 2 * pi, length.out = n + 1L)[seq_len(n)]
  vertices <- cbind(cos(angle), sin(angle), 0)
  faces <- cbind(0L, seq_len(n - 2L), seq_len(n - 2L) + 1L)
  SurfaceGeometry(vertices, faces, hemi)
}

cifti_test_image <- function(path) {
  skip_if_not("surface_values" %in% getNamespaceExports("neuroim2"),
              "Installed neuroim2 has no CIFTI surface reader")
  read_cifti <- getExportedValue("neuroim2", "read_cifti")
  read_cifti(path)
}

cifti_fixture <- function(name) {
  cifti_test_image(test_path("fixtures", "cifti", name))
}

test_that("the adapter explains the reader requirement for older neuroim2", {
  if ("surface_values" %in% getNamespaceExports("neuroim2")) {
    expect_error(as_surface_vector(NULL, "left", NULL), "must be a neuroim2 CiftiImage")
  } else {
    expect_error(as_surface_vector(NULL, "left", NULL), "CIFTI support requires neuroim2")
  }
})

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

test_that("Conte69 reference maps agree with NiBabel on the supplied meshes", {
  # Unpack https://www.nitrc.org/frs/download.php/8541/cifti-2_test_data-1.2.zip
  # and point this variable at its cifti-2_test_data directory.
  directory <- Sys.getenv("NEUROSURF_CIFTI_TEST_DATA")
  skip_if(!nzchar(directory), "Public Conte69 fixture directory not configured")
  image <- cifti_test_image(file.path(
    directory, "Conte69.MyelinAndCorrThickness.32k_fs_LR.dscalar.nii"
  ))

  # NiBabel 5.3.2 BrainModelAxis.vertex + 1 as little-endian int32, and
  # image.dataobj values in that brain-model order, map by map, as float64.
  index_hash <- c(
    L = "a35aff6fa1532c97d525be95fb7985599c97dd64970c837857870c5097a3d8ce",
    R = "bff0678f4f7f22968507798c75a5fa2cc4edfef24c8cae01d9d75175c1d3bf3a"
  )
  value_hash <- c(
    L = "5cea52fb75b1e0d94e3bc891beeec2385f0c3b7b7ce21dc58ff9e32d0012a070",
    R = "be5eb26fb01cec1e5beb06a3b8dc9aa3139c9bd9da0e00e5780a5c1c37163668"
  )
  sha256_le <- function(x, size) {
    bytes <- writeBin(x, raw(), size = size, endian = "little")
    digest::digest(bytes, algo = "sha256", serialize = FALSE)
  }
  for (side in c("L", "R")) {
    mesh <- read_surf_geometry(file.path(
      directory, sprintf("Conte69.%s.inflated.32k_fs_LR.surf.gii", side)
    ))
    surface <- as_surface_vector(image, side, mesh)
    nodes <- indices(surface)
    data <- as.matrix(surface)
    expect_identical(dim(data), c(32492L, 2L))
    expect_identical(colnames(data), c("MyelinMap_BC_decurv", "corrThickness"))
    expect_identical(sha256_le(nodes, 4L), index_hash[[side]])
    expect_identical(sha256_le(as.numeric(data[nodes, ]), 8L), value_hash[[side]])
    expect_true(all(is.na(data[-nodes, ])))
    opposite <- if (side == "L") "R" else "L"
    expect_error(as_surface_vector(image, opposite, mesh), "does not match")
  }
})
