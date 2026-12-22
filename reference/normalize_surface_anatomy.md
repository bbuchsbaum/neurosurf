# Normalize an anatomical surface underlay

Converts curvature or sulcal depth to a centered display metric in
\[-0.5, 0.5\], suitable for the surfview curvature layer. This changes
only anatomical shading, never statistical values or surface
coordinates.

## Usage

``` r
normalize_surface_anatomy(
  metric,
  style = c("continuous", "binary", "soft"),
  midpoint = NULL,
  invert = FALSE
)
```

## Arguments

- metric:

  Finite numeric anatomy values, one per vertex.

- style:

  `"continuous"` robust linear scaling, `"binary"` folding contrast, or
  `"soft"`: a sigmoid two-tone (`0.5 * tanh(4 x / q98)`) that reads as
  crisp gyri and sulci without the binary style's jagged vertex-step
  edges.

- midpoint:

  Boundary between dark and light. NULL uses the median, including for
  the historical \[0, 1\] output of
  [`curvature()`](https://bbuchsbaum.github.io/neurosurf/reference/curvature-methods.md).
  Use zero for a native signed metric whose anatomical boundary is zero.

- invert:

  Reverse dark/light polarity. Select this from the source metric's sign
  convention; signs differ between curvature producers.

## Value

A numeric vector in \[-0.5, 0.5\]. Constant metrics remain neutral.

## Examples

``` r
normalize_surface_anatomy(c(-2, -1, 0, 1, 2))
#> [1] -0.50 -0.25  0.00  0.25  0.50
normalize_surface_anatomy(c(-2, -1, 0, 1, 2), "binary", midpoint = 0)
#> [1] -0.5 -0.5  0.0  0.5  0.5
```
