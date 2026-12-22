# Shiny bindings for surfwidget

Output and render functions for using surfwidget within Shiny
applications and interactive Rmd documents.

Change a widget that is already displayed in a Shiny application.

Change the color map used by an existing surfwidget.

Modify the minimum and maximum values used for data mapping.

Set the threshold limits for showing surface data.

Replace the per-vertex colors of an existing surfwidget.

Adjust the overlay opacity of an existing surfwidget.

Adjust the zoom level of a surfwidget widget.

Change how fast a surfwidget turns when it is dragged.

## Usage

``` r
surfwidgetOutput(outputId, width = "100%", height = "400px")

renderSurfwidget(expr, env = parent.frame(), quoted = FALSE)

updateSurfwidgetConfig(session, id, config)

updateColorMap(widget, colorMap)

updateIRange(widget, min, max)

updateThreshold(widget, min, max)

updateVertexColors(widget, colors)

updateAlpha(widget, alpha)

updateZoom(widget, zoom)

updateRotationSpeed(widget, speed)
```

## Arguments

- outputId:

  output variable to read from

- width, height:

  Must be a valid CSS unit (like `'100%'`, `'400px'`, `'auto'`) or a
  number, which will be coerced to a string and have `'px'` appended.

- expr:

  An expression that generates a surfwidget

- env:

  The environment in which to evaluate `expr`.

- quoted:

  Is `expr` a quoted expression (with
  [`quote()`](https://rdrr.io/r/base/substitute.html))? This is useful
  if you want to save an expression in a variable.

- session:

  The `session` object passed to function given to `shinyServer`.

- id:

  The ID of the surfwidget output.

- config:

  A named list of changes. `colorMap`, `irange`, `thresh`, `alpha`,
  `vertexColors` and `zoom` act as the matching `update*` function does;
  `vertexColors = NULL` returns to the data colouring. Other entries are
  the
  [`surfwidget`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md)
  `config` options.

- widget:

  A surfwidget object as returned by
  [`surfwidget`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md).

- colorMap:

  A vector of at least two colours defining the new colour map, or the
  name of one of the viewer's colour maps, such as `"viridis"`.

- min, max:

  For `updateIRange()`, the data values at the two ends of the colour
  map. For `updateThreshold()`, the limits of the hidden band: values
  from `min` to `max` inclusive are not coloured, and equal limits show
  every value. (Static renderers such as
  [`render_surface_rgba`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
  do colour a value exactly at their threshold.) A map drawn with the
  default colours keeps them centred on zero when its range changes.

- colors:

  Colours to show instead of the data: one colour for all vertices, one
  per vertex (left hemisphere first when there are two), or a list with
  elements `left` and `right`. `NA` leaves the anatomy showing, a colour
  with an alpha channel is blended over it, and `NULL` returns to the
  data colouring.

- alpha:

  Numeric opacity value between 0 (transparent) and 1 (opaque).

- zoom:

  Camera distance from the surface, in surface units; smaller values are
  closer.

- speed:

  Numeric rotation speed; the viewer's default is 2.

## Value

For `surfwidgetOutput`, a Shiny UI element for displaying the widget.
For `renderSurfwidget`, a server-side render function. For
`updateColorMap`, `updateIRange`, `updateThreshold`,
`updateVertexColors`, `updateAlpha`, `updateZoom`, and
`updateRotationSpeed`, the modified widget. For
`updateSurfwidgetConfig`, `NULL`, invisibly.

## Details

The `update*` functions return a modified widget: call them before the
widget is displayed, or inside `renderSurfwidget()`. They act on the
displayed map of every hemisphere, and the colour key follows.
`updateSurfwidgetConfig()` instead changes a widget already on the page
of a running Shiny application.

Explicit vertex colours stand in for the displayed map and hide its
colour key, since they have no scale. The last instruction wins:
`updateColorMap()`, `updateIRange()` and `updateThreshold()` return to
colouring by data, as does `updateVertexColors(widget, NULL)`.
`updateAlpha()` applies to whichever is shown. In a scene with several
maps, the colours show only while the map they replaced is selected.

## Examples

``` r
geom <- example_surface_geometry()
widget <- surfwidget(geom, data = c(-2, -1, 1, 2))
widget <- updateThreshold(widget, -1.5, 1.5)
widget <- updateColorMap(widget, c("blue", "white", "red"))
# Explicit colours; NA leaves the anatomy showing
coloured <- updateVertexColors(widget, c("red", "blue", NA, "gold"))
```
