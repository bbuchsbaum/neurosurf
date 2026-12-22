#' @param data Optional. Numeric vector of data values for each vertex.
#' @param cmap Optional colour map. The default, \code{NULL}, uses
#'   \code{\link{surface_palette}} (diverging when the range spans zero), or
#'   greys when a \code{SurfaceGeometry} is shown without data.
#' @param irange Optional. Intensity range for data visualization.
#' @param thresh Optional. Threshold range for data visualization.
#' @param vertexColors Optional explicit colours, shown in place of the data
#'   colouring: one colour, or one per vertex of the geometry (for a
#'   \code{NeuroSurface} defined on a subset of vertices, also one per data
#'   value). \code{NA} leaves the anatomy showing. See
#'   \code{\link{updateVertexColors}} for how they combine with later updates.
#' @param alpha Opacity of the surface (0 to 1).
#' @param curvature Optional numeric vector of curvature values for each vertex.
#'   If not supplied for a \code{SurfaceGeometry} object, it is computed via
#'   \code{curvature(x)}.
#' @param colorbar Logical; if \code{TRUE} (default), render a colorbar when a
#'   colormap is used.
#' @param colorbar_label Optional character label shown alongside the colorbar.
#' @param layers Legacy list of additional single-surface data layers. New code
#'   should pass \code{\link{surface_layer}} objects to
#'   \code{\link{surface_scene}}.
#' @param config Configuration for legacy single-surface calls:
#'   \describe{
#'     \item{\code{preset}}{Appearance preset used while adapting the object.
#'       The default is \code{"paper-light"}.}
#'     \item{\code{mode}}{\code{"report"} for the curated report toolbar or
#'       \code{"viewer"} for a bare viewer.}
#'     \item{\code{shininess}}{Numeric between 0 and 100. Controls the shininess of the material. Higher values create a more polished appearance. Default is 30.}
#'     \item{\code{specularColor}}{Character. Hex color code for the specular highlights. Default is "#111111".}
#'     \item{\code{flatShading}}{Logical scalar. If \code{TRUE}, uses flat shading; if \code{FALSE}, uses smooth shading. Default is \code{FALSE}.}
#'     \item{\code{ambientLightColor}}{Character. Hex color code for the ambient light. Default is "#404040".}
#'     \item{\code{directionalLightColor}}{Character. Hex color code for the directional light. Default is "#ffffff".}
#'     \item{\code{directionalLightIntensity}}{Numeric between 0 and 1. Intensity of the directional light. Default is 0.5.}
#'   }
#'   Unknown elements are ignored with a warning. \code{showControls} and
#'   \code{controlType} are deprecated; report widgets do not load Tweakpane.
#'
#' @details An argument that the method for \code{x} does not use is an error,
#'   so a misspelled option cannot be silently dropped.
#'
#' @import htmlwidgets
#' @importFrom grDevices col2rgb rgb rainbow colorRampPalette
#'
#' @examples
#' \donttest{
#' geom <- example_surface_geometry()
#' surfwidget(geom)
#' }
#'
#' @rdname surfwidget-methods
#' @export
setMethod("surfwidget", signature(x = "SurfaceGeometry"),
  function(x, width = NULL, height = NULL, data = NULL, cmap = NULL,
           irange = NULL, thresh = c(0,0), vertexColors = NULL, alpha = 1,
           curvature = NULL, colorbar = TRUE, colorbar_label = NULL,
           layers = NULL, config = list(), ...) {
    .surfwidget_check_dots(...)

    curv_vals <- curvature
    if (is.null(curv_vals)) {
      curv_vals <- curvature(x)
    }

    # Without data, show the curvature itself as grey anatomy.
    if (is.null(data)) {
      data <- curvature(x)
      if (is.null(cmap)) {
        cmap <- grDevices::gray.colors(256, start = 0.3, end = 0.9)
      }
    }

    # Create a NeuroSurface and call its method
    neuro_surface <- NeuroSurface(x, indices=nodes(x), data)
    surfwidget(neuro_surface, width, height, cmap = cmap, irange = irange,
               thresh = thresh, vertexColors = vertexColors, alpha = alpha,
               curvature = curv_vals, colorbar = colorbar,
               colorbar_label = colorbar_label, layers = layers,
               config = config)
  }
)

#' @rdname surfwidget-methods
#' @export
setMethod("surfwidget", signature(x = "NeuroSurface"),
  function(x, width = NULL, height = NULL, cmap = NULL,
           irange = NULL, thresh = c(0,0), vertexColors = NULL,
           alpha = 1, curvature = NULL, colorbar = TRUE,
           colorbar_label = NULL, layers = NULL,
           config = list(), ...) {
    .surfwidget_check_dots(...)

    if (is.null(irange)) {
      irange <- .scene_limits(NULL, list(x@data), "data")
    }
    auto <- is.null(cmap)
    if (auto) cmap <- .ns_auto_palette(x@data, irange)
    curv_vals <- curvature
    if (is.null(curv_vals)) {
      curv_vals <- curvature(x@geometry)
    }
    # Create a ColorMappedNeuroSurface and call its method
    color_mapped_surface <- ColorMappedNeuroSurface(x@geometry, x@indices, x@data, cmap = cmap,
                                irange = irange, thresh=thresh)
    widget <- surfwidget(color_mapped_surface, width, height, thresh = thresh,
                         vertexColors = vertexColors, alpha = alpha,
                         curvature = curv_vals, colorbar = colorbar,
                         colorbar_label = colorbar_label, layers = layers,
                         config = config)
    # The viewer picks from these again when the range of a map with default
    # colours changes, so that zero stays at the middle.
    if (auto) {
      types <- c("two_sided", "positive", "negative")
      widget$x$autoPalette <- lapply(
        stats::setNames(types, types),
        function(type) .scene_color_ramp(surface_palette(type))
      )
    }
    widget
  }
)

#' @rdname surfwidget-methods
#' @export
setMethod("surfwidget", signature(x = "ColorMappedNeuroSurface"),
  function(x, width = NULL, height = NULL, thresh = NULL, vertexColors = NULL,
           alpha = 1, curvature = NULL, colorbar = TRUE,
           colorbar_label = NULL, layers = NULL,
           config = list(), ...) {
    .surfwidget_check_dots(...)

    if (is.null(thresh)) {
      thresh <- x@thresh
    }

    curv_vals <- curvature
    if (is.null(curv_vals)) {
      curv_vals <- curvature(x@geometry)
    }

    geom <- resolve_surface_geometry(x@geometry)
    hemi <- .scene_hemi(geom@hemi)
    layer_list <- list(surface_layer(
      "data",
      values = x@data,
      indices = x@indices,
      colormap = x@cmap,
      limits = x@irange,
      threshold = thresh,
      opacity = alpha,
      legend = list(title = colorbar_label %||% "data", visible = colorbar)
    ))

    if (!is.null(layers)) {
      layer_list <- c(layer_list, lapply(seq_along(layers), function(i) {
        layer <- layers[[i]]
        if (inherits(layer, "SurfaceLayer")) return(layer)
        name <- layer$label %||% layer$id %||% paste0("layer_", i)
        if (is.null(layer$data)) {
          stop("legacy layer '", name, "' must provide 'data'", call. = FALSE)
        }
        surface_layer(
          name,
          values = layer$data,
          indices = layer$indices,
          colormap = layer$cmap %||% "viridis",
          limits = layer$color_range %||% layer$irange,
          threshold = layer$thresh %||% layer$threshold,
          opacity = layer$alpha %||% 1,
          visible = layer$visible %||% TRUE,
          legend = list(title = name, visible = layer$colorbar %||% TRUE)
        )
      }))
    }

    scene_args <- list(
      layers = layer_list,
      curvature = curv_vals,
      fallback = paste0("Interactive ", hemi,
                        "-hemisphere surface; map: data."),
      alt_text = paste0("Interactive ", hemi,
                        "-hemisphere cortical surface showing data."),
      preset = config$preset %||% "paper-light",
      mode = config$mode %||% "report"
    )
    scene_args[[hemi]] <- geom
    scene <- do.call(surface_scene, scene_args)
    widget <- surfwidget(scene, width = width, height = height,
                         config = config)
    if (is.null(vertexColors)) return(widget)
    n <- nrow(coords(geom))
    if (length(vertexColors) == length(x@indices) && length(vertexColors) != n) {
      vertexColors <- replace(rep(NA_character_, n), x@indices, vertexColors)
    }
    updateVertexColors(widget, vertexColors)
  }
)

#' @rdname surfwidget-methods
#' @export
setMethod("surfwidget", signature(x = "VertexColoredNeuroSurface"),
  function(x, width = NULL, height = NULL, alpha = 1, curvature = NULL,
           colorbar = TRUE, colorbar_label = NULL,
           layers = NULL,
           config = list(), ...) {

    .surfwidget_check_dots(...)
    # The colours are explicit, so the values only identify the vertices.
    ids <- as.numeric(seq_along(x@colors))
    mapped <- ColorMappedNeuroSurface(
      x@geometry, x@indices, ids, c("#808080", "#808080"), .ns_widen_limits(range(ids)),
      c(0, 0)
    )
    surfwidget(mapped, width = width, height = height, alpha = alpha,
               vertexColors = x@colors, curvature = curvature,
               colorbar = colorbar, colorbar_label = colorbar_label,
               layers = layers, config = config)
  }
)

#' @rdname surfwidget-methods
#' @export
setMethod("surfwidget", signature(x = "SurfaceScene"),
  function(x, width = NULL, height = NULL, config = list(), ...) {
    .surfwidget_check_dots(...)
    config <- process_config(config)
    mount_options <- list(
      lazy = TRUE,
      preset = x@preset,
      controls = identical(x@mode, "report"),
      mode = x@mode
    )
    mount_options$bilateralGroup <- .scene_bilateral_group(x)
    widget_data <- list(
      scene = surface_scene_manifest(x, asset_mode = "inline"),
      options = mount_options,
      config = config,
      fallback = x@fallback,
      altText = x@alt_text,
      initialView = if (identical(x@mode, "report")) "lateral",
      calls = list()
    )
    widget <- create_widget(widget_data, width, height)
    htmlwidgets::prependContent(
      widget,
      htmltools::tags$noscript(
        htmltools::tags$div(class = "surfwidget-author-fallback", x@fallback)
      )
    )
  }
)

#' @rdname plot_js-methods
#' @export
setMethod("plot_js", signature(x = "SurfaceGeometry"),
  function(x, width = NULL, height = NULL, ...) {
    surfwidget(x, width = width, height = height, ...)
  }
)

# Reject arguments no method consumes, naming them.
#' @noRd
.surfwidget_check_dots <- function(...) {
  if (!...length()) return(invisible(NULL))
  given <- ...names()
  if (is.null(given)) given <- rep("", ...length())
  given[is.na(given) | !nzchar(given)] <- "<unnamed>"
  stop("unused argument(s) in surfwidget(): ", paste(given, collapse = ", "),
       call. = FALSE)
}

# Helper function to create the widget
#' @noRd
#' @keywords internal
create_widget <- function(surface_data, width, height) {
  htmlwidgets::createWidget(
    name = 'surfwidget',
    surface_data,
    width = width,
    height = height,
    package = 'neurosurf'
  )
}

# Helper function to process config options
#' @noRd
#' @keywords internal
process_config <- function(config) {
  if (length(config) == 0) return(config)

  known_keys <- c(
    "shininess", "specularColor", "flatShading",
    "ambientLightColor", "directionalLightColor",
    "directionalLightIntensity", "color",
    "materialType", "showControls", "controlType",
    "rotationSpeed", "initialZoom", "ambientLightIntensity",
    "preset", "mode"
  )

  unknown <- setdiff(names(config), known_keys)
  if (length(unknown) > 0) {
    warning("Ignoring unknown config key(s): ", paste(unknown, collapse = ", "))
    config[unknown] <- NULL
  }

  if ("showControls" %in% names(config)) {
    warning("'showControls' is deprecated; use SurfaceScene mode='report' or mode='viewer'.")
    config$showControls <- NULL
  }

  if ("controlType" %in% names(config)) {
    warning("'controlType' is deprecated; report controls no longer use Tweakpane.")
    config$controlType <- NULL
  }

  if ("preset" %in% names(config)) {
    .scene_nonempty_string(config$preset, "config$preset")
    config$preset <- NULL
  }

  if ("mode" %in% names(config) && !config$mode %in% c("report", "viewer")) {
    stop("'config$mode' must be 'report' or 'viewer'", call. = FALSE)
  }
  config$mode <- NULL

  # convert colors
  color_config_keys <- c("color", "ambientLightColor", "directionalLightColor", "specularColor")
  for (key in color_config_keys) {
    if (key %in% names(config) && is.character(config[[key]])) {
      config[[key]] <- color_to_hex(config[[key]])
    }
  }

  # validate numeric and logical options
  if ("shininess" %in% names(config)) {
    val <- config$shininess
    if (!is.numeric(val) || length(val) != 1 || val < 0 || val > 100) {
      warning("Invalid 'shininess' value; expected numeric in [0,100].")
      config$shininess <- NULL
    }
  }

  if ("directionalLightIntensity" %in% names(config)) {
    val <- config$directionalLightIntensity
    if (!is.numeric(val) || length(val) != 1 || val < 0 || val > 1) {
      warning("Invalid 'directionalLightIntensity' value; expected numeric in [0,1].")
      config$directionalLightIntensity <- NULL
    }
  }

  if ("ambientLightIntensity" %in% names(config)) {
    val <- config$ambientLightIntensity
    if (!is.numeric(val) || length(val) != 1 || val < 0 || val > 1) {
      warning("Invalid 'ambientLightIntensity' value; expected numeric in [0,1].")
      config$ambientLightIntensity <- NULL
    }
  }

  if ("rotationSpeed" %in% names(config)) {
    val <- config$rotationSpeed
    if (!is.numeric(val) || length(val) != 1 || val < 0) {
      warning("Invalid 'rotationSpeed' value; expected non-negative numeric scalar.")
      config$rotationSpeed <- NULL
    }
  }

  if ("initialZoom" %in% names(config)) {
    val <- config$initialZoom
    if (!is.numeric(val) || length(val) != 1 || val <= 0) {
      warning("Invalid 'initialZoom' value; expected positive numeric scalar.")
      config$initialZoom <- NULL
    }
  }

  if ("showControls" %in% names(config)) {
    val <- config$showControls
    if (!is.logical(val) || length(val) != 1) {
      warning("Invalid 'showControls' value; expected logical scalar.")
      config$showControls <- NULL
    }
  }

  if ("flatShading" %in% names(config)) {
    val <- config$flatShading
    if (!is.logical(val) || length(val) != 1) {
      warning("Invalid 'flatShading' value; expected logical scalar.")
      config$flatShading <- NULL
    }
  }

  config
}

# Helper function to convert R color to hex
#' @noRd
#' @keywords internal
color_to_hex <- function(color) {
  rgb_values <- col2rgb(color)
  sprintf("#%02X%02X%02X", rgb_values[1], rgb_values[2], rgb_values[3])
}


#' Show an interactive surface widget
#'
#' This is a convenience wrapper around \code{\link{surfwidget}} for quick,
#' interactive inspection of a single surface. It returns an HTML widget that
#' can be used in R Markdown documents or Shiny applications.
#'
#' @param x A \code{SurfaceGeometry}, \code{NeuroSurface}, or related object
#'   supported by \code{\link{surfwidget}}.
#' @param data Optional numeric vector of data values for each vertex when
#'   \code{x} is a \code{SurfaceGeometry}. Ignored if \code{x} already carries
#'   data (e.g., a \code{NeuroSurface}).
#' @param ... Additional arguments passed on to \code{\link{surfwidget}}.
#'
#' @return An \code{htmlwidget} object.
#'
#' @examples
#' \donttest{
#' fs <- load_fsaverage_std8("inflated")
#' show_surface_widget(fs$lh)
#' }
#'
#' @export
show_surface_widget <- function(x, data = NULL, ...) {
  if (inherits(x, "SurfaceGeometry")) {
    surfwidget(x, data = data, ...)
  } else {
    surfwidget(x, ...)
  }
}



#' Shiny bindings for surfwidget
#'
#' Output and render functions for using surfwidget within Shiny
#' applications and interactive Rmd documents.
#'
#' @param outputId output variable to read from
#' @param width,height Must be a valid CSS unit (like \code{'100\%'},
#'   \code{'400px'}, \code{'auto'}) or a number, which will be coerced to a
#'   string and have \code{'px'} appended.
#' @param expr An expression that generates a surfwidget
#' @param env The environment in which to evaluate \code{expr}.
#' @param quoted Is \code{expr} a quoted expression (with \code{quote()})? This
#'   is useful if you want to save an expression in a variable.
#'
#' @details The \code{update*} functions return a modified widget: call them
#'   before the widget is displayed, or inside \code{renderSurfwidget()}. They
#'   act on the displayed map of every hemisphere, and the colour key follows.
#'   \code{updateSurfwidgetConfig()} instead changes a widget already on the
#'   page of a running Shiny application.
#'
#'   Explicit vertex colours stand in for the displayed map and hide its
#'   colour key, since they have no scale. The last instruction wins:
#'   \code{updateColorMap()}, \code{updateIRange()} and
#'   \code{updateThreshold()} return to colouring by data, as does
#'   \code{updateVertexColors(widget, NULL)}. \code{updateAlpha()} applies to
#'   whichever is shown. In a scene with several maps, the colours show only
#'   while the map they replaced is selected.
#'
#' @return For \code{surfwidgetOutput}, a Shiny UI element for displaying the widget.
#'   For \code{renderSurfwidget}, a server-side render function.
#'   For \code{updateColorMap}, \code{updateIRange}, \code{updateThreshold},
#'   \code{updateVertexColors}, \code{updateAlpha}, \code{updateZoom}, and
#'   \code{updateRotationSpeed}, the modified widget. For
#'   \code{updateSurfwidgetConfig}, \code{NULL}, invisibly.
#' @examples
#' geom <- example_surface_geometry()
#' widget <- surfwidget(geom, data = c(-2, -1, 1, 2))
#' widget <- updateThreshold(widget, -1.5, 1.5)
#' widget <- updateColorMap(widget, c("blue", "white", "red"))
#' # Explicit colours; NA leaves the anatomy showing
#' coloured <- updateVertexColors(widget, c("red", "blue", NA, "gold"))
#' @rdname surfwidget-shiny
#'
#' @export
surfwidgetOutput <- function(outputId, width = '100%', height = '400px'){
  htmlwidgets::shinyWidgetOutput(outputId, 'surfwidget', width, height, package = 'neurosurf')
}

#' @rdname surfwidget-shiny
#' @export
renderSurfwidget <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) { expr <- substitute(expr) } # force quoted
  htmlwidgets::shinyRenderWidget(expr, surfwidgetOutput, env, quoted = TRUE)
}

invoke_widget_method <- function(widget, method, ...) {
  if (!inherits(widget, "surfwidget")) {
    stop("'widget' must come from surfwidget().", call. = FALSE)
  }
  widget$x$calls <- c(widget$x$calls, list(.surfwidget_call(method, ...)))
  widget
}

#' @noRd
.surfwidget_call <- function(method, ...) {
  list(method = method, args = list(...))
}

#' @noRd
.surfwidget_number <- function(x, name, lower = -Inf, upper = Inf) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < lower ||
      x > upper) {
    stop("'", name, "' must be one finite number",
         if (is.finite(lower) && is.finite(upper)) {
           paste0(" between ", lower, " and ", upper)
         },
         ".", call. = FALSE)
  }
  as.numeric(x)
}

#' @noRd
.surfwidget_pair <- function(min, max, strict = FALSE) {
  min <- .surfwidget_number(min, "min")
  max <- .surfwidget_number(max, "max")
  if (min > max || (strict && min == max)) {
    stop("'min' must ", if (strict) "be less than" else "not exceed", " 'max'.",
         call. = FALSE)
  }
  c(min, max)
}

# Colours as the hex strings the viewer parses. NA is kept: it marks a vertex
# without a colour.
#' @noRd
.surfwidget_hex <- function(colors, name) {
  if (all(is.na(colors))) colors <- as.character(colors)
  if (!is.character(colors) || !length(colors)) {
    stop("'", name, "' must be a character vector of colours.", call. = FALSE)
  }
  out <- rep(NA_character_, length(colors))
  ok <- !is.na(colors)
  rgba <- tryCatch(grDevices::col2rgb(colors[ok], alpha = TRUE),
                   error = function(e) {
                     stop("'", name, "': ", conditionMessage(e), call. = FALSE)
                   })
  opaque <- rgba[4L, ] == 255
  out[ok] <- grDevices::rgb(rgba[1L, ], rgba[2L, ], rgba[3L, ], rgba[4L, ],
                            maxColorValue = 255)
  out[ok][opaque] <- substr(out[ok][opaque], 1L, 7L)
  out
}

# Vertex colours keyed by hemisphere. `counts` holds the scene's vertex counts
# by hemisphere, or NULL when only the browser knows them (Shiny updates).
#' @noRd
.surfwidget_vertex_colors <- function(colors, counts = NULL) {
  if (is.null(colors)) return(NULL)
  if (is.list(colors)) {
    if (is.null(names(colors)) || any(!nzchar(names(colors)))) {
      stop("a list of 'colors' must be named by hemisphere (left, right).",
           call. = FALSE)
    }
    names(colors) <- .scene_mapping_names(colors)
    if (!is.null(counts) &&
        (anyDuplicated(names(colors)) ||
         !setequal(names(colors), names(counts)))) {
      stop("'colors' must name each hemisphere of the scene: ",
           paste(names(counts), collapse = ", "), ".", call. = FALSE)
    }
    colors <- lapply(colors, .surfwidget_hex, name = "colors")
    for (id in names(counts)) {
      if (length(colors[[id]]) == 1L) {
        colors[[id]] <- rep(colors[[id]], counts[[id]])
      }
      if (length(colors[[id]]) != counts[[id]]) {
        stop("'colors' has ", length(colors[[id]]), " entries for ",
             counts[[id]], " ", id, " vertices.", call. = FALSE)
      }
    }
    return(lapply(colors, I))
  }
  colors <- .surfwidget_hex(colors, "colors")
  if (is.null(counts)) return(I(colors))
  total <- sum(counts)
  if (length(colors) == 1L) colors <- rep(colors, total)
  if (length(colors) != total) {
    stop("'colors' has ", length(colors), " entries for ", total,
         " vertices.", call. = FALSE)
  }
  lapply(split(colors, rep(factor(names(counts), names(counts)), counts)), I)
}

#' Update Surfwidget Configuration
#'
#' Change a widget that is already displayed in a Shiny application.
#'
#' @param session The \code{session} object passed to function given to \code{shinyServer}.
#' @param id The ID of the surfwidget output.
#' @param config A named list of changes. \code{colorMap}, \code{irange},
#'   \code{thresh}, \code{alpha}, \code{vertexColors} and \code{zoom} act as
#'   the matching \code{update*} function does; \code{vertexColors = NULL}
#'   returns to the data colouring. Other entries are the
#'   \code{\link{surfwidget}} \code{config} options.
#'
#' @rdname surfwidget-shiny
#' @export
updateSurfwidgetConfig <- function(session, id, config) {
  config <- .scene_record(config, "config")
  build <- list(
    colorMap = function(v) .surfwidget_call("setColorMap", .scene_color_ramp(.scene_colormap(v))),
    irange = function(v) {
      v <- .surfwidget_pair(v[1L], v[2L], strict = TRUE)
      .surfwidget_call("setIRange", v[1L], v[2L])
    },
    thresh = function(v) {
      v <- .surfwidget_pair(v[1L], v[2L])
      .surfwidget_call("setThreshold", v[1L], v[2L])
    },
    alpha = function(v) {
      .surfwidget_call("setAlpha", .surfwidget_number(v, "alpha", 0, 1))
    },
    vertexColors = function(v) {
      .surfwidget_call("setVertexColors", .surfwidget_vertex_colors(v))
    },
    zoom = function(v) .surfwidget_call("setZoom", .surfwidget_number(v, "zoom"))
  )
  # In the caller's order, since the last colouring instruction wins.
  calls <- lapply(intersect(names(config), names(build)), function(key) {
    build[[key]](config[[key]])
  })
  rest <- process_config(config[setdiff(names(config), names(build))])
  session$sendCustomMessage(
    type = "neurosurf-surfwidget-config",
    list(id = id, config = rest, calls = calls)
  )
  invisible(NULL)
}


#' Update Surface Color Map
#'
#' Change the color map used by an existing surfwidget.
#'
#' @param widget A surfwidget object as returned by \code{\link{surfwidget}}.
#' @param colorMap A vector of at least two colours defining the new colour
#'   map, or the name of one of the viewer's colour maps, such as
#'   \code{"viridis"}.
#'
#' @export
#' @rdname surfwidget-shiny
updateColorMap <- function(widget, colorMap) {
  invoke_widget_method(widget, "setColorMap",
                       .scene_color_ramp(.scene_colormap(colorMap)))
}


#' Update Data Intensity Range
#'
#' Modify the minimum and maximum values used for data mapping.
#'
#' @param min,max For \code{updateIRange()}, the data values at the two ends
#'   of the colour map. For \code{updateThreshold()}, the limits of the hidden
#'   band: values from \code{min} to \code{max} inclusive are not coloured,
#'   and equal limits show every value. (Static renderers such as
#'   \code{\link{render_surface_rgba}} do colour a value exactly at their
#'   threshold.) A map drawn with the default colours keeps them centred on
#'   zero when its range changes.
#'
#' @export
#' @rdname surfwidget-shiny
updateIRange <- function(widget, min, max) {
  range <- .surfwidget_pair(min, max, strict = TRUE)
  invoke_widget_method(widget, "setIRange", range[1L], range[2L])
}


#' Update Display Threshold
#'
#' Set the threshold limits for showing surface data.
#'
#' @export
#' @rdname surfwidget-shiny
updateThreshold <- function(widget, min, max) {
  band <- .surfwidget_pair(min, max)
  invoke_widget_method(widget, "setThreshold", band[1L], band[2L])
}


#' Update Vertex Colors
#'
#' Replace the per-vertex colors of an existing surfwidget.
#'
#' @param colors Colours to show instead of the data: one colour for all
#'   vertices, one per vertex (left hemisphere first when there are two), or a
#'   list with elements \code{left} and \code{right}. \code{NA} leaves the
#'   anatomy showing, a colour with an alpha channel is blended over it, and
#'   \code{NULL} returns to the data colouring.
#'
#' @export
#' @rdname surfwidget-shiny
updateVertexColors <- function(widget, colors) {
  counts <- vapply(widget$x$scene$geometries, `[[`, numeric(1), "vertexCount")
  invoke_widget_method(widget, "setVertexColors",
                       .surfwidget_vertex_colors(colors, counts))
}


#' Update Surface Opacity
#'
#' Adjust the overlay opacity of an existing surfwidget.
#'
#' @param alpha Numeric opacity value between 0 (transparent) and 1 (opaque).
#'
#' @export
#' @rdname surfwidget-shiny
updateAlpha <- function(widget, alpha) {
  invoke_widget_method(widget, "setAlpha",
                       .surfwidget_number(alpha, "alpha", 0, 1))
}

#' Update Zoom Level
#'
#' Adjust the zoom level of a surfwidget widget.
#'
#' @param zoom Camera distance from the surface, in surface units; smaller
#'   values are closer.
#' @export
#' @rdname surfwidget-shiny
updateZoom <- function(widget, zoom) {
  invoke_widget_method(widget, "setZoom", .surfwidget_number(zoom, "zoom"))
}

#' Update Rotation Speed
#'
#' Change how fast a surfwidget turns when it is dragged.
#'
#' @param speed Numeric rotation speed; the viewer's default is 2.
#' @export
#' @rdname surfwidget-shiny
updateRotationSpeed <- function(widget, speed) {
  invoke_widget_method(widget, "setRotationSpeed",
                       .surfwidget_number(speed, "speed", 0))
}

#' Debugging Helper for surfwidget
#'
#' This function helps diagnose issues with surfwidget rendering by checking
#' common problems and providing debugging information.
#'
#' @param x The surface object you're trying to visualize
#' @param verbose Logical, whether to print detailed information
#'
#' @return Invisibly returns a list of diagnostic information
#'
#' @examples
#' \donttest{
#' # Load a surface and check it
#' surf_file <- system.file("extdata", "std.8_lh.smoothwm.asc", package="neurosurf")
#' surf <- read_surf(surf_file)
#' debug_surfwidget(surf)
#' }
#'
#' @export
debug_surfwidget <- function(x, verbose = TRUE) {
  diagnostics <- list()
  
  if (verbose) {
    cat("=== surfwidget Diagnostic Report ===\n\n")
  }
  
  # Check object class
  obj_class <- class(x)[1]
  diagnostics$class <- obj_class
  if (verbose) {
    cat("Object class:", obj_class, "\n")
  }
  
  # Check basic structure
  if (inherits(x, "SurfaceGeometry")) {
    n_vertices <- nrow(coords(x))
    n_faces <- ncol(x@mesh$it)
    hemi <- x@hemi
    
    diagnostics$n_vertices <- n_vertices
    diagnostics$n_faces <- n_faces
    diagnostics$hemisphere <- hemi
    
    if (verbose) {
      cat("Vertices:", n_vertices, "\n")
      cat("Faces:", n_faces, "\n") 
      cat("Hemisphere:", hemi, "\n")
    }
    
    # Check for common issues
    issues <- character(0)
    
    if (n_vertices == 0) {
      issues <- c(issues, "No vertices found")
    }
    
    if (n_faces == 0) {
      issues <- c(issues, "No faces found")
    }
    
    if (is.null(x@mesh)) {
      issues <- c(issues, "Mesh is NULL")
    }
    
    if (length(issues) > 0) {
      diagnostics$issues <- issues
      if (verbose) {
        cat("\nWARNING: Issues found:\n")
        for (issue in issues) {
          cat("  -", issue, "\n")
        }
      }
    } else {
      diagnostics$issues <- "None"
      if (verbose) {
        cat("\nOK: Basic structure looks good\n")
      }
    }
    
  } else if (inherits(x, "NeuroSurface")) {
    geom_diag <- debug_surfwidget(x@geometry, verbose = FALSE)
    diagnostics <- c(diagnostics, geom_diag)
    
    n_data <- length(x@data)
    n_indices <- length(x@indices)
    
    diagnostics$n_data_points <- n_data
    diagnostics$n_indices <- n_indices
    
    if (verbose) {
      cat("Geometry info:\n")
      cat("  Vertices:", geom_diag$n_vertices, "\n")
      cat("  Faces:", geom_diag$n_faces, "\n")
      cat("  Hemisphere:", geom_diag$hemisphere, "\n")
      cat("Data info:\n")
      cat("  Data points:", n_data, "\n")
      cat("  Indices:", n_indices, "\n")
    }
    
    # Check data consistency
    if (n_data != n_indices) {
      diagnostics$data_issues <- "Data length doesn't match indices length"
      if (verbose) {
        cat("\nWARNING: Data/indices length mismatch\n")
      }
    }
  }
  
  # JavaScript debugging instructions
  if (verbose) {
    cat("\n=== JavaScript Debugging ===\n")
    cat("1. Open browser developer tools (F12)\n")
    cat("2. Go to Console tab\n")
    cat("3. Look for error messages in red\n")
    cat("4. For a log of the viewer's actions, run: surfview.setDebug(true)\n")
    cat("   then switch maps or views; reloading the page turns it off\n\n")
    
    cat("=== Common Solutions ===\n")
    cat("- If widget is blank: Check JavaScript console for errors\n")
    cat("- If data doesn't show: Verify data ranges and color mapping\n")
    cat("- If widget doesn't load: Check if WebGL is supported\n")
    cat("- Try with a simpler surface first\n")
  }
  
  invisible(diagnostics)
}
