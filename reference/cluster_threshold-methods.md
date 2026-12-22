# Apply Cluster-Extent Threshold to Surface Data

Apply Cluster-Extent Threshold to Surface Data

## Usage

``` r
cluster_threshold(x, threshold, size, ...)

# S4 method for class 'NeuroSurfaceVector'
cluster_threshold(x, threshold, size = 10, index = 1)

# S4 method for class 'NeuroSurface'
cluster_threshold(x, threshold, size = 10)
```

## Arguments

- x:

  Object to threshold

- threshold:

  the two-element threshold `c(lower, upper)` used to define connected
  components; vertices with values `<= lower` or `>= upper` are retained
  (two-tailed), as in `conn_comp()`

- size:

  the minimum size of the connected components to keep

- ...:

  Additional arguments

- index:

  the index/column of the underlying data matrix to cluster

## Value

A `NeuroSurface` in which vertices outside the retained clusters are 0
and missing values remain `NA`. For a `NeuroSurfaceVector`, it holds the
column selected by `index`.

## See also

[`conn_comp`](https://bbuchsbaum.github.io/neuroim2/reference/conn_comp-methods.html)
