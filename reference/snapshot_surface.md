# Snapshot a surface to a PNG

Convenience helper for vignettes and reports: renders a surface with
[`view_surface()`](https://bbuchsbaum.github.io/neurosurf/reference/view_surface.md)
onto an off-screen rgl device and saves a PNG. When `rgl.useNULL()` is
`TRUE` (headless builds), a proper snapshot requires the `webshot2`
package; otherwise a blank image is likely and an empty path is
returned. For static output that does not depend on a GL session, use
[`render_surface_rgba`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
or
[`surface_figure`](https://bbuchsbaum.github.io/neurosurf/reference/surface_figure.md).

## Usage

``` r
snapshot_surface(surfgeom, file = NULL, width = 1200, height = 900, ...)
```

## Arguments

- surfgeom:

  A
  [`SurfaceGeometry`](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceGeometry-class.md)
  object.

- file:

  Output path for the PNG. Defaults to the current knitr figure path
  when knitting, otherwise a temporary file.

- width, height:

  Device size in pixels (controls render resolution).

- ...:

  Additional arguments passed to
  [`view_surface`](https://bbuchsbaum.github.io/neurosurf/reference/view_surface.md).

## Value

The file path (invisibly). Callers can use
[`knitr::include_graphics()`](https://rdrr.io/pkg/knitr/man/include_graphics.html)
or read the image via
[`png::readPNG()`](https://rdrr.io/pkg/png/man/readPNG.html). In
headless mode without `webshot2`, an empty character vector is returned.

## Examples

``` r
geom <- example_surface_geometry()
# Needs an OpenGL window, or webshot2 with a browser
if (interactive()) {
  file <- snapshot_surface(geom, viewpoint = "lateral")
  unlink(file)
}
# Works anywhere
panel <- render_surface_rgba(geom, 1:4, width = 120, height = 90)
file <- write_surface_rgba(panel, tempfile(fileext = ".png"))
unlink(file)
```
