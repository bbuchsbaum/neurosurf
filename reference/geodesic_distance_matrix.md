# All-pairs geodesic distance matrix (chunked)

All-pairs geodesic distance matrix (chunked)

## Usage

``` r
geodesic_distance_matrix(
  geometry,
  vertices = NULL,
  targets = NULL,
  weights = NULL,
  mode = c("dense", "sparse"),
  chunk_size = 2000,
  cache = TRUE,
  cache_key = NULL,
  algorithm = c("dijkstra")
)
```

## Arguments

- geometry:

  `SurfaceGeometry`, `LabeledNeuroSurface`, `NeuroSurface`, or an
  `igraph`.

- vertices:

  Optional integer vector of source vertices. Defaults to all vertices.

- targets:

  Optional integer vector of target vertices. Defaults to `vertices`
  (square matrix).

- weights:

  Optional numeric edge weights (defaults to `E(g)$dist`).

- mode:

  Output mode: `"dense"` (default, a base matrix) or `"sparse"`
  (`dgCMatrix`).

- chunk_size:

  Number of source vertices per Dijkstra batch.

- cache:

  Logical; cache symmetric results when `targets` is NULL or identical
  to `vertices`. Cached results are looked up by the mesh edges, their
  weights, `vertices` and `mode`. At most 256 MB is kept, dropping the
  oldest results first; see
  [`clear_geodesic_cache`](https://bbuchsbaum.github.io/neurosurf/reference/clear_geodesic_cache.md).

- cache_key:

  Optional label added to the cache lookup, to keep otherwise identical
  queries apart.

- algorithm:

  Only "dijkstra" is currently implemented.

## Value

A distance matrix (dense or sparse) of size
`length(vertices) x length(targets)`.

## Details

Pairs with no connecting path have distance `Inf`. A sparse matrix would
read as 0 there, so `mode = "sparse"` is an error if any requested pair
is unreachable. Every pair is stored in either mode: sparse output is a
class for downstream code that needs it, and takes more memory than
dense output, not less.

## Examples

``` r
geom <- example_surface_geometry()
dmat <- geodesic_distance_matrix(geom, vertices = 1:2)
```
