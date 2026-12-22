# Find Boundaries Between Regions on a Surface

This generic function identifies boundaries between different regions or
parcellations on a surface. The implementation depends on the class of
the input object.

## Usage

``` r
findBoundaries(x, method = "midpoint", ...)

# S4 method for class 'NeuroSurface'
findBoundaries(
  x,
  method = c("midpoint", "edge_vertices", "faces", "smooth"),
  ...
)
```

## Arguments

- x:

  A
  [`NeuroSurface`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurface-class.md)
  object whose `data` slot contains integer ROI labels. Every vertex of
  the geometry needs a label; `indices` may list the vertices in any
  order.

- method:

  Boundary method passed to
  [`find_roi_boundaries`](https://bbuchsbaum.github.io/neurosurf/reference/find_roi_boundaries.md).
  One of `"midpoint"` (default, crisp single-width contours),
  `"edge_vertices"`, `"faces"`, or `"smooth"`.

- ...:

  Additional arguments passed to
  [`find_roi_boundaries`](https://bbuchsbaum.github.io/neurosurf/reference/find_roi_boundaries.md).

## Value

An object containing boundary information. The specific structure
depends on the method implementation.

A list as returned by
[`find_roi_boundaries`](https://bbuchsbaum.github.io/neurosurf/reference/find_roi_boundaries.md).

## Details

This function provides a high-level interface for finding boundaries
between different regions on a surface mesh. It typically returns
coordinates and metadata describing the boundaries between regions.

## See also

[`find_roi_boundaries`](https://bbuchsbaum.github.io/neurosurf/reference/find_roi_boundaries.md)

[`find_roi_boundaries`](https://bbuchsbaum.github.io/neurosurf/reference/find_roi_boundaries.md)

## Examples

``` r
# \donttest{
# Requires surface with ROI labels
# boundaries <- findBoundaries(labeled_surface)
# }
```
