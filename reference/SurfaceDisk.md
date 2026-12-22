# Create a Region on Surface

Creates a Region on a Surface from a radius and surface

## Usage

``` r
SurfaceDisk(surf, index, radius, max_order = NULL)
```

## Arguments

- surf:

  a `SurfaceGeometry`, `NeuroSurface` or `NeuroSurfaceVector`

- index:

  the index of the central surface node. Must be a numeric integer value
  within `1:length(nodes(surf))`.

- radius:

  the size in mm of the geodesic radius. Must be a single positive
  numeric value.

- max_order:

  optional maximum number of edges between `index` and a vertex of the
  disk. By default only `radius` limits the disk.

## Value

For a `SurfaceGeometry`, an `ROISurface` containing the vertices closer
than `radius` to `index`, nearest first. For a `NeuroSurface` or
`NeuroSurfaceVector`, an `ROISurfaceVector` with one row per data column
and one column per vertex of the disk; vertices for which `surf` has no
data are omitted.

## Details

The igraph associated with `surf` must have an edge attribute named
`dist` containing numeric weights with no `NA` values.

## Examples

``` r
geom <- example_surface_geometry()
indices(SurfaceDisk(geom, index = 1, radius = 1.2))
#> [1] 1 2 3 4

surf <- NeuroSurface(geom, indices = 1:4, data = c(10, 20, 30, 40))
values(SurfaceDisk(surf, index = 1, radius = 1.2))
#>      [,1] [,2] [,3] [,4]
#> [1,]   10   20   30   40
```
