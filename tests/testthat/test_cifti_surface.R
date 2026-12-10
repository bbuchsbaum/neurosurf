test_that("as_surface_vector maps a NiBabel CIFTI cortex model by mesh node", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("neuroim2", "0.19.2")

  fixture <- test_path("fixtures", "cifti", "two-map.dscalar.nii")
  image <- neuroim2::read_cifti(fixture)
  vertices <- cbind(seq_len(6), rep(0, 6), rep(0, 6))
  faces <- rbind(c(0L, 1L, 2L), c(0L, 2L, 3L),
                 c(0L, 3L, 4L), c(0L, 4L, 5L))
  mesh <- SurfaceGeometry(vertices, faces, hemi = "lh")

  surface <- as_surface_vector(image, "left", mesh)

  expect_s4_class(surface, "NeuroSurfaceVector")
  expect_equal(indices(surface), c(5L, 2L))
  expect_equal(dim(surface@data), c(6L, 2L))
  expect_equal(unname(as.matrix(surface@data[c(5L, 2L), ])),
               rbind(c(21, 41), c(22, 42)))
  expect_true(all(is.na(as.matrix(surface@data[c(1L, 3L, 4L, 6L), ]))))
  expect_equal(colnames(surface@data), c("first & map", "second map"))

  selected <- as_surface_vector(image, "lh", mesh, maps = 2L)
  expect_equal(dim(selected@data), c(6L, 1L))
  expect_equal(as.vector(selected@data[c(5L, 2L), 1L]), c(41, 42))
  expect_equal(colnames(selected@data), "second map")
})

test_that("as_surface_vector rejects an incompatible mesh", {
  skip_if_not_installed("xml2")
  skip_if_not_installed("neuroim2", "0.19.2")

  image <- neuroim2::read_cifti(test_path("fixtures", "cifti", "two-map.dscalar.nii"))
  vertices <- cbind(seq_len(5), rep(0, 5), rep(0, 5))
  faces <- rbind(c(0L, 1L, 2L), c(0L, 2L, 3L), c(0L, 3L, 4L))

  expect_error(
    as_surface_vector(image, "left", SurfaceGeometry(vertices, faces, "rh")),
    "mesh@hemi"
  )
  expect_error(
    as_surface_vector(image, "left", SurfaceGeometry(vertices, faces, "both")),
    "mesh@hemi"
  )
  expect_error(
    as_surface_vector(image, "left", SurfaceGeometry(vertices, faces, "lh")),
    "vertex count"
  )
})
