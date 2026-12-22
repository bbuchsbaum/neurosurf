# Marching-triangle threshold segments

Computes exact linear threshold crossings from the same vertex-scalar
model used by
[`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md).
Positive and negative levels are handled as independent regions for
two-sided maps.

## Usage

``` r
surface_threshold_segments(
  vertices,
  faces,
  values,
  threshold,
  tail = c("two_sided", "positive", "negative")
)
```

## Arguments

- vertices:

  N by 2 or N by 3 projected vertex coordinates.

- faces:

  F by 3 one-based vertex indices.

- values:

  Numeric scalar per vertex.

- threshold:

  Positive threshold magnitude.

- tail:

  Two-sided, positive, or negative levels.

## Value

A data frame with two rows per threshold segment.

## Examples

``` r
geom <- example_surface_geometry()
surface_threshold_segments(coords(geom), faces(geom), c(0, 1, 2, 3),
                           threshold = 1.5, tail = "positive")
#>      x    y    z level face_id segment_id
#> 1 0.50 0.50 0.00   1.5       1          1
#> 2 0.00 0.75 0.00   1.5       1          1
#> 3 0.75 0.00 0.25   1.5       2          2
#> 4 0.00 0.00 0.50   1.5       2          2
#> 5 0.00 0.75 0.00   1.5       3          3
#> 6 0.00 0.00 0.50   1.5       3          3
#> 7 0.50 0.50 0.00   1.5       4          4
#> 8 0.75 0.00 0.25   1.5       4          4
```
