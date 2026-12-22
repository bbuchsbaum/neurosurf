# Compute Connected Components on a Surface

This method identifies connected components on a NeuroSurface object
based on a given threshold.

## Usage

``` r
# S4 method for class 'NeuroSurfaceVector'
conn_comp(x, threshold, index = 1)

# S4 method for class 'NeuroSurface'
conn_comp(x, threshold)
```

## Arguments

- x:

  A `NeuroSurface` object representing the surface data.

- threshold:

  A numeric vector of length 2, `c(lower, upper)`. The test is
  two-tailed: a vertex is retained when its value is `<= threshold[1]`
  or `>= threshold[2]`; values strictly between the two thresholds are
  excluded. Use `c(-Inf, upper)` for a positive one-tailed threshold or
  `c(lower, Inf)` for a negative one.

- index:

  the index/column of the underlying data matrix to cluster

## Value

A list containing two `NeuroSurface` objects:

- index:

  A `NeuroSurface` object where each vertex is labeled with its
  component index.

- size:

  A `NeuroSurface` object where each vertex is labeled with the size of
  its component.

## Details

This method computes connected components on the surface by:

1.  Thresholding the surface data, retaining vertices with values
    `<= threshold[1]` or `>= threshold[2]`.

2.  Creating a subgraph of the surface mesh containing only the vertices
    that pass the threshold.

3.  Identifying connected components in this subgraph.

4.  Assigning component indices and sizes to the original vertices.

Vertices that do not pass the threshold are assigned a value of 0 in
both output surfaces. A missing value never passes. Vertices without
data (those not listed in `indices(x)`) belong to no component and do
not connect their neighbours.

## See also

[`NeuroSurface`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurface.md),
[`components`](https://r.igraph.org/reference/components.html)

## Examples

``` r
# Load a sample surface from the package
surf_file <- system.file("extdata", "std.8_lh.inflated.asc", package = "neurosurf")
surf_geom <- read_surf_geometry(surf_file)
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_lh.inflated.asc

# Create random data for the surface with some clusters
n_vertices <- nrow(coords(surf_geom))
set.seed(123)
random_data <- rnorm(n_vertices, mean = 0, sd = 1)

# Create a few clusters of higher values
cluster_centers <- sample(1:n_vertices, 5)
g <- graph(surf_geom)

# For each cluster center, set nearby vertices to higher values
for (center in cluster_centers) {
  # Get neighbors within 2 steps
  neighbors <- unlist(igraph::neighborhood(g, 2, center))
  random_data[neighbors] <- random_data[neighbors] + 2
}

# Create a NeuroSurface object
neuro_surf <- NeuroSurface(geometry = surf_geom,
                          indices = 1:n_vertices,
                          data = random_data)

# Find connected components with threshold c(-Inf, 1.5)
# This will identify clusters where values are >= 1.5
components <- conn_comp(neuro_surf, c(-Inf, 1.5))

# Check the number of components found
max(series(components$index, seq_len(n_vertices)))
#> [1] 37

# Check the size of the largest component
max(series(components$size, seq_len(n_vertices)))
#> [1] 21

# Count vertices in components of size >= 10
sum(series(components$size, seq_len(n_vertices)) >= 10)
#> [1] 58
```
