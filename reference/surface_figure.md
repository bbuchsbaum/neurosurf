# Static multi-view surface figure with a shared colour scale

Renders one or both hemispheres from several canonical views with
[`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
and arranges the panels into a single figure with an optional colour
bar. All panels share the same threshold, limits, and palette, so the
figure carries one interpretable colour scale.

## Usage

``` r
surface_figure(
  lh = NULL,
  rh = NULL,
  values,
  anatomy = NULL,
  views = c("lateral", "medial"),
  threshold = 0,
  tail = c("two_sided", "positive", "negative"),
  limits = NULL,
  palette = NULL,
  overlay_alpha = 1,
  alpha_ramp = 0,
  camera_mode = c("canonical", "presentation"),
  cortex_mask = NULL,
  legend = TRUE,
  legend_title = NULL,
  panel_width = 720,
  panel_height = 450,
  antialias = 3L,
  labels = TRUE,
  ...
)

# S3 method for class 'surface_figure'
plot(x, ...)

# S3 method for class 'surface_figure'
print(x, ...)
```

## Arguments

- lh, rh:

  [SurfaceGeometry](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceGeometry.md)
  objects for the hemispheres to draw. Supply at least one. Each must
  declare the matching hemisphere.

- values:

  Vertex values. With both hemispheres, a named list with elements
  `lh`/`rh` (or `left`/`right`); with one hemisphere, a numeric vector
  or a one-element named list.

- anatomy:

  Optional anatomy metric (for example curvature from a matching white
  surface), in the same form as `values`.

- views:

  Character vector of camera views drawn for each hemisphere, from
  `"lateral"`, `"medial"`, `"dorsal"`, `"ventral"`. Lateral and medial
  views are rows with one column per hemisphere. With both hemispheres,
  dorsal and ventral views show the hemispheres together in one panel,
  placed as a column beside the other views.

- threshold, tail, limits, palette, overlay_alpha, alpha_ramp,
  camera_mode:

  Shared rendering contract applied to every panel; see
  [`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md).
  `limits` defaults to the finite range of `values` across hemispheres.

- cortex_mask:

  Optional cortex-domain mask, in the same form as `values`.

- legend:

  Draw a colour bar beneath the panels.

- legend_title:

  Text under the colour bar, typically the statistic and its units.

- panel_width, panel_height:

  Pixel dimensions of each rendered panel.

- antialias:

  Integer supersampling factor per panel.

- labels:

  Draw hemisphere and view headers. A figure with a single panel never
  has them.

- ...:

  Additional arguments passed to every
  [`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
  call.

- x:

  A `surface_figure` object.

## Value

A `surface_figure` object: the rendered `surface_rgba` panels plus
layout and colour-scale metadata.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws it and
invisibly returns it.

## Details

This is the package's high-level entry point for a static, publication
figure. It runs headlessly (CI, cluster, Quarto, PDF) and requires
neither OpenGL nor a browser.
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
[`print()`](https://rdrr.io/r/base/print.html) draw the figure on the
current graphics device;
[`write_surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_figure.md)
writes it to PNG.

## See also

[`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
for the single-panel contract,
[`write_surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_figure.md)
to write PNG output, and
[`surfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md)
for the interactive HTML counterpart.

## Examples

``` r
# \donttest{
fs <- load_fsaverage_std8("inflated")
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_lh.inflated.asc
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_rh.inflated.asc
stat <- lapply(fs[c("lh", "rh")], function(g) coords(g)[, 3] / 10)
fig <- surface_figure(
  lh = fs$lh, rh = fs$rh,
  values = stat,
  threshold = 1, limits = c(-3, 3),
  legend_title = "z",
  panel_width = 300, panel_height = 200
)
plot(fig)

# }
```
