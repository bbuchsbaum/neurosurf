test_that("legacy surfwidget calls adapt to SurfaceScene", {
  geom <- scene_test_geometry("lh")
  surface <- ColorMappedNeuroSurface(
    geom, 1:4, c(-1.5, -0.25, 0.4, 1.8),
    grDevices::colorRampPalette(c("blue", "white", "red"))(8),
    c(-2, 2), c(-1, 1)
  )
  widget <- surfwidget(
    surface,
    layers = list(list(
      label = "curvature",
      data = rep(0.5, 4),
      cmap = c("#707070", "#e0e0e0"),
      color_range = c(0, 1)
    ))
  )

  expect_s3_class(widget, "htmlwidget")
  expect_identical(widget$x$scene$schemaVersion, "surfview.scene.v1")
  expect_equal(names(widget$x$scene$layers), c("data", "curvature"))
  expect_equal(widget$x$scene$layers$data$threshold, c(-1, 1))
  expect_equal(widget$x$scene$layers$data$limits, c(-2, 2))
  # The viewer steps through the colours it is given, so the ramp between the
  # two is filled in: 0.5 on a 0-1 scale is the grey halfway, not the first.
  ramp <- toupper(widget$x$scene$layers$curvature$colorMap)
  expect_equal(ramp[c(1L, length(ramp))], c("#707070", "#E0E0E0"))
  middle <- grDevices::col2rgb(ramp[[(length(ramp) + 1L) / 2]])
  expect_lte(max(abs(middle - 168)), 1)
  expect_true(widget$x$options$controls)
  expect_identical(widget$x$options$preset, "paper-light")
  expect_match(widget$x$fallback, "left-hemisphere")
})

test_that("legacy empty layers fail instead of producing a blank map", {
  geom <- scene_test_geometry("lh")
  surface <- ColorMappedNeuroSurface(
    geom, 1:4, 1:4, c("#440154", "#fde725"), c(1, 4), c(0, 0)
  )
  expect_error(surfwidget(surface, layers = list(list(label = "empty"))),
               "must provide 'data'")
})

test_that("Tweakpane-era config is explicitly deprecated", {
  scene <- surface_scene(
    left = scene_test_geometry("lh"),
    layers = surface_layer("signal", 1:4),
    fallback = "Fallback.", alt_text = "Alt text."
  )
  expect_warning(surfwidget(scene, config = list(showControls = TRUE)),
                 "deprecated")
  expect_warning(surfwidget(scene, config = list(controlType = "pane")),
                 "Tweakpane")
})

widget_calls <- function(widget) {
  vapply(widget$x$calls, `[[`, character(1), "method")
}

test_that("a short colour vector is blended, keeping its colours in place", {
  ramp <- neurosurf:::.scene_color_ramp(c("#0000FF", "#FFFFFF", "#FF0000"))
  expect_gte(length(ramp), 256L)
  expect_equal(ramp[c(1L, (length(ramp) + 1L) / 2, length(ramp))],
               c("#0000FF", "#FFFFFF", "#FF0000"))
  long <- grDevices::hcl.colors(200)
  expect_identical(neurosurf:::.scene_color_ramp(long), long)
  expect_identical(neurosurf:::.scene_color_ramp("viridis"), "viridis")
  # Names and alpha channels are not understood by the viewer.
  expect_equal(surface_layer("a", 1:4, colormap = c("red", "blue"))$colormap,
               c("#FF0000", "#0000FF"))
  expect_warning(surface_layer("a", 1:4, colormap = c("#FF000080", "blue")),
                 "alpha channel")
})

test_that("vertexColors reaches the viewer, one colour per vertex", {
  geom <- scene_test_geometry("lh")
  plain <- surfwidget(geom)
  expect_length(plain$x$calls, 0L)
  widget <- surfwidget(geom, vertexColors = c("red", NA, "#00FF0080", "blue"))
  expect_equal(widget_calls(widget), "setVertexColors")
  sent <- widget$x$calls[[1]]$args[[1]]
  expect_equal(unclass(sent$left), c("#FF0000", NA, "#00FF0080", "#0000FF"))
  # Serialised as the binding reads it.
  json <- as.character(jsonlite::toJSON(widget$x$calls[[1]], auto_unbox = TRUE,
                                        na = "null", null = "null"))
  expect_match(json, '["#FF0000",null,"#00FF0080","#0000FF"]', fixed = TRUE)

  one <- surfwidget(geom, vertexColors = "red")
  expect_equal(unclass(one$x$calls[[1]]$args[[1]]$left), rep("#FF0000", 4))
  expect_error(surfwidget(geom, vertexColors = c("red", "blue")), "4 vertices")
  expect_error(surfwidget(geom, vertexColors = "nonsense"), "invalid color")
  expect_error(surfwidget(geom, vertexColors = 1:4), "character")
})

test_that("vertexColors on a partial surface follow its indices", {
  geom <- scene_test_geometry("lh")
  surface <- NeuroSurface(geom, c(4L, 2L), c(1, 2))
  widget <- surfwidget(surface, vertexColors = c("red", "blue"))
  expect_equal(unclass(widget$x$calls[[1]]$args[[1]]$left),
               c(NA, "#0000FF", NA, "#FF0000"))
  coloured <- VertexColoredNeuroSurface(geom, c(4L, 2L), c("#FF0000", "#0000FF"))
  widget <- surfwidget(coloured)
  expect_equal(unclass(widget$x$calls[[1]]$args[[1]]$left),
               c(NA, "#0000FF", NA, "#FF0000"))
})

test_that("updateVertexColors covers both hemispheres and can be undone", {
  scene <- surface_scene(
    scene_test_geometry("lh"), scene_test_geometry("rh"),
    surface_layer("a", list(left = 1:4, right = 1:4)),
    fallback = "f", alt_text = "a"
  )
  widget <- surfwidget(scene)
  both <- updateVertexColors(widget, rep(c("red", "blue"), each = 4))
  sent <- both$x$calls[[1]]$args[[1]]
  expect_equal(names(sent), c("left", "right"))
  expect_equal(unclass(sent$right), rep("#0000FF", 4))
  named <- updateVertexColors(widget, list(rh = "blue", lh = rep("red", 4)))
  expect_equal(unclass(named$x$calls[[1]]$args[[1]]$right), rep("#0000FF", 4))
  cleared <- updateVertexColors(both, NULL)
  expect_equal(widget_calls(cleared), rep("setVertexColors", 2))
  expect_identical(cleared$x$calls[[2]]$args, list(NULL))
  expect_error(updateVertexColors(widget, rep("red", 4)), "8 vertices")
  expect_error(updateVertexColors(widget, list(left = "red")), "each hemisphere")
})

test_that("widget updates validate their values", {
  widget <- surfwidget(scene_test_geometry("lh"))
  expect_equal(updateThreshold(widget, -1, 2)$x$calls[[1]]$args, list(-1, 2))
  expect_error(updateThreshold(widget, 2, -1), "exceed")
  expect_error(updateThreshold(widget, NA, 1), "finite")
  expect_error(updateIRange(widget, 1, 1), "less than")
  expect_error(updateAlpha(widget, 2), "between 0 and 1")
  expect_error(updateColorMap(widget, NA_character_), "colormap")
  expect_error(updateThreshold(list(), 0, 1), "surfwidget")
})

test_that("the binding handles every call that R sends", {
  js <- readLines(system.file("htmlwidgets", "surfwidget.js",
                              package = "neurosurf"))
  widget <- surfwidget(scene_test_geometry("lh"))
  widget <- updateColorMap(widget, c("red", "blue"))
  widget <- updateIRange(widget, 0, 1)
  widget <- updateThreshold(widget, 0, 1)
  widget <- updateVertexColors(widget, "red")
  widget <- updateAlpha(widget, 0.5)
  widget <- updateZoom(widget, 100)
  widget <- updateRotationSpeed(widget, 1)
  for (method in widget_calls(widget)) {
    expect_true(any(grepl(paste0('case "', method, '"'), js, fixed = TRUE)),
                info = method)
  }
})

test_that("updateSurfwidgetConfig sends calls in order, then options", {
  sent <- NULL
  session <- list(sendCustomMessage = function(type, message) {
    sent <<- list(type = type, message = message)
  })
  neurosurf::updateSurfwidgetConfig(session, "w", list(
    vertexColors = "red", thresh = c(-1, 1), rotationSpeed = 3
  ))
  expect_equal(sent$type, "neurosurf-surfwidget-config")
  expect_equal(vapply(sent$message$calls, `[[`, "", "method"),
               c("setVertexColors", "setThreshold"))
  expect_equal(sent$message$calls[[2]]$args, list(-1, 1))
  expect_equal(sent$message$config, list(rotationSpeed = 3))
  expect_error(neurosurf::updateSurfwidgetConfig(session, "w",
                                                 list(thresh = 1)), "finite")
})

test_that("an unknown surfwidget argument is an error, not ignored", {
  geom <- scene_test_geometry("lh")
  surface <- NeuroSurface(geom, 1:4, 1:4)
  mapped <- ColorMappedNeuroSurface(geom, 1:4, 1:4, c("#000000", "#FFFFFF"),
                                    c(1, 4), c(0, 0))
  coloured <- VertexColoredNeuroSurface(geom, 1:4, rep("#FF0000", 4))
  scene <- surface_scene(geom, layers = surface_layer("a", 1:4),
                         fallback = "f", alt_text = "a")
  for (x in list(geom, surface, mapped, coloured, scene)) {
    expect_error(surfwidget(x, treshold = c(-1, 1)), "treshold")
  }
})

test_that("a constant map gets a scale of non-zero width", {
  surface <- NeuroSurface(scene_test_geometry("lh"), 1:4, rep(3, 4))
  limits <- surfwidget(surface)$x$scene$layers$data$limits
  expect_lt(limits[[1]], 3)
  expect_gt(limits[[2]], 3)
})

test_that("default colours travel with the widget so a new range recentres them", {
  geom <- example_surface_geometry()
  auto <- surfwidget(geom, data = c(-2, 0, 1, 6))
  expect_named(auto$x$autoPalette, c("two_sided", "positive", "negative"))
  expect_true(all(lengths(auto$x$autoPalette) >= 128L))
  chosen <- surfwidget(geom, data = c(-2, 0, 1, 6), cmap = c("#000000", "#FFFFFF"))
  expect_null(chosen$x$autoPalette)
})
