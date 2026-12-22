# Construct Neighborhood Graph from Surface Mesh

This generic function constructs a neighborhood graph from a surface
mesh using edge weights. It allows for flexible definition of
neighborhoods based on edge radius and custom edge weights.

## Usage

``` r
neighbor_graph(x, radius, edgeWeights = missing(), nodes = missing(), ...)

# S4 method for class 'igraph,numeric,missing,missing'
neighbor_graph(
  x,
  radius,
  edgeWeights = NULL,
  nodes = NULL,
  distance_type = c("geodesic", "euclidean", "spherical")
)

# S4 method for class 'SurfaceGeometry,numeric,missing,missing'
neighbor_graph(
  x,
  radius,
  edgeWeights = NULL,
  nodes = NULL,
  distance_type = c("geodesic", "euclidean", "spherical")
)

# S4 method for class 'SurfaceGeometry,numeric,numeric,missing'
neighbor_graph(
  x,
  radius,
  edgeWeights,
  distance_type = c("geodesic", "euclidean", "spherical")
)

# S4 method for class 'SurfaceGeometry,numeric,numeric,numeric'
neighbor_graph(
  x,
  radius,
  edgeWeights,
  nodes,
  distance_type = c("geodesic", "euclidean", "spherical")
)

# S4 method for class 'SurfaceGeometry,numeric,missing,numeric'
neighbor_graph(
  x,
  radius,
  nodes,
  distance_type = c("geodesic", "euclidean", "spherical")
)
```

## Arguments

- x:

  An object representing a surface mesh. The specific class depends on
  the method implementation.

- radius:

  Numeric. The edge radius defining the neighborhood extent.

- edgeWeights:

  Numeric vector. Custom weights for edges, used to define edge
  distances.

- nodes:

  Integer-valued numeric vector (integer or double storage). The subset
  of nodes to use in graph construction. If NULL, all nodes are used.

- ...:

  Additional arguments passed to methods.

- distance_type:

  the type of distance metric to use

## Value

An object representing the constructed neighborhood graph. The specific
class depends on the method implementation.

## Details

The neighborhood graph is constructed by considering edges within the
specified radius and applying the provided edge weights. This function
is particularly useful in neuroimaging analyses for defining local
connectivity on brain surfaces.

The result has the same vertices as the surface mesh. Each requested
node has a directed edge to every node within `radius`, itself included,
with the distance stored in the `dist` edge attribute.

## See also

[`graph`](https://bbuchsbaum.github.io/neurosurf/reference/graph-methods.md),
[`vertices`](https://bbuchsbaum.github.io/neurosurf/reference/vertices-methods.md)

## Examples

``` r
# \donttest{
geom <- example_surface_geometry()
graph <- neighbor_graph(geom, radius = 1)
igraph::vcount(graph)
#> [1] 4
# }

# \donttest{
# Build a neighbor graph from a simple SurfaceGeometry
geom <- example_surface_geometry()
g_geom <- neighbor_graph(geom, radius = 1)
igraph::vcount(g_geom)
#> [1] 4
# }
```
