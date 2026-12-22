# Every scene here is drawn on rgl's NULL device.
local_null_scene <- function(env = parent.frame()) {
  withr::local_options(rgl.useNULL = TRUE, .local_envir = env)
  withr::defer(while (rgl::cur3d() != 0) rgl::close3d(), envir = env)
}

drawn_colors <- function() {
  ids <- rgl::ids3d()
  mesh <- ids$id[ids$type == "triangles"][[1]]
  rgl::rgl.attrib(mesh, "colors")
}

test_that("all twelve views are rotations facing the named side", {
  views <- neurosurf:::surface_views
  expect_length(views, 12L)
  toward <- list(
    left_lateral = c(-1, 0, 0), left_medial = c(1, 0, 0),
    right_lateral = c(1, 0, 0), right_medial = c(-1, 0, 0)
  )
  for (side in c("left", "right")) {
    toward[[paste0(side, "_anterior")]] <- c(0, 1, 0)
    toward[[paste0(side, "_posterior")]] <- c(0, -1, 0)
    toward[[paste0(side, "_dorsal")]] <- c(0, 0, 1)
    toward[[paste0(side, "_ventral")]] <- c(0, 0, -1)
  }
  expect_setequal(names(views), names(toward))
  for (name in names(toward)) {
    rotation <- views[[name]][1:3, 1:3]
    expect_equal(det(rotation), 1, info = name)
    expect_equal(crossprod(rotation), diag(3), info = name)
    expect_equal(rotation[3, ], toward[[name]], info = name)
  }
  # Superior is up in the views that show it.
  for (name in grep("dorsal|ventral", names(views), value = TRUE,
                    invert = TRUE)) {
    expect_equal(views[[name]][2, 1:3], c(0, 0, 1), info = name)
  }
})

test_that("view_surface accepts a camera matrix and rejects a bad one", {
  local_null_scene()
  geom <- example_surface_geometry()
  camera <- neurosurf:::surface_views$right_dorsal
  view_surface(geom, vals = 1:4, viewpoint = camera)
  expect_equal(unname(rgl::par3d("userMatrix")), camera, tolerance = 1e-6)
  expect_error(view_surface(geom, viewpoint = diag(3)), "4 x 4")
  expect_error(view_surface(geom, viewpoint = "sideways"), "should be one of")
})

test_that("a bad argument leaves the current scene alone", {
  local_null_scene()
  geom <- example_surface_geometry()
  view_surface(geom, vals = 1:4)
  before <- rgl::ids3d()
  expect_error(view_surface(geom, vals = 1:5))
  expect_equal(rgl::ids3d(), before)
})

test_that("bgcol = NA shows values on white", {
  local_null_scene()
  view_surface(example_surface_geometry(), vals = c(-2, 0, 1, 2), bgcol = NA,
               thresh = c(-1.5, 1.5), cmap = c("#0000FF", "#FF0000"))
  colors <- unique(round(drawn_colors()[, 1:3], 2))
  expect_true(any(rowSums(colors) == 3))
  expect_true(any(colors[, 1] == 1 & colors[, 3] == 0))
})

test_that("an infinite threshold limit is one-sided", {
  fade <- neurosurf:::.ns_fade_blend
  vals <- c(-9, 0, 2, 2.25, 5)
  got <- fade(rep("#FF0000", 5), rep("#000000", 5), vals, c(-Inf, 2))
  red <- grDevices::col2rgb(got)[1, ]
  expect_equal(red[c(1, 2, 3, 5)], c(0, 0, 0, 255))
  expect_true(red[4] > 0 && red[4] < 255)
})

test_that("labels are drawn in their own colours", {
  lookup <- neurosurf:::.ns_label_colors
  cols <- c("#FF0000", "#00FF00", "#0000FF")
  # Codes 2 and 3 alone used to take the first two colours.
  expect_equal(lookup(c(2, 3, NA), cols), c("#00FF00", "#0000FF", NA))
  expect_equal(lookup(c(10, 1, 2), cols), c("#0000FF", "#FF0000", "#00FF00"))
  expect_warning(out <- lookup(c(1, 9), cols), "9")
  expect_equal(out, c("#FF0000", NA))

  local_null_scene()
  geom <- example_surface_geometry()
  labelled <- new("LabeledNeuroSurface", geometry = geom, indices = 1:4,
                  data = c(2, 2, 3, 3), labels = c("a", "b", "c"), cols = cols)
  plot(labelled)
  colors <- drawn_colors()
  expect_false(any(colors[, 1] > colors[, 2] & colors[, 1] > colors[, 3]))
  expect_true(any(colors[, 2] > colors[, 1]))
  expect_true(any(colors[, 3] > colors[, 1]))
})
