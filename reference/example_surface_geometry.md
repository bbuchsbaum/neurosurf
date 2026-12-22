# A tiny example surface

A four-vertex left-hemisphere tetrahedron, small enough for examples and
tests. See
[`load_fsaverage_std8`](https://bbuchsbaum.github.io/neurosurf/reference/load_fsaverage_std8.md)
for a cortical surface.

## Usage

``` r
example_surface_geometry()
```

## Value

A `SurfaceGeometry` object.

## Examples

``` r
geom <- example_surface_geometry()
nodes(geom)
#> [1] 1 2 3 4
```
