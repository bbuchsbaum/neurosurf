# Compute Graph Laplacian

Compute Graph Laplacian

## Usage

``` r
laplacian(x, normalized, weights, ...)

# S4 method for class 'SurfaceGeometry,missing,missing'
laplacian(x)

# S4 method for class 'SurfaceGeometry,missing,numeric'
laplacian(x, weights)

# S4 method for class 'SurfaceGeometry,logical,missing'
laplacian(x, normalized)

# S4 method for class 'SurfaceGeometry,logical,numeric'
laplacian(x, normalized, weights)
```

## Arguments

- x:

  Object to compute Laplacian from

- normalized:

  Logical; whether to normalize the Laplacian

- weights:

  Edge weights for weighted Laplacian matrix

- ...:

  Additional arguments

## Value

A sparse Laplacian matrix of class `dgCMatrix`

## Details

For a `SurfaceGeometry`, the Laplacian is \\L = D - A\\, where \\A\\ is
the (weighted) adjacency matrix of the mesh and \\D\\ its diagonal
matrix of row sums. Edges have weight 1 unless `weights` supplies one
value per edge, in the order of `igraph::E(graph(x))`. With
`normalized = TRUE` the result is the symmetric normalized Laplacian
\\I - D^{-1/2} A D^{-1/2}\\. `normalized` defaults to `FALSE`.

## Examples

``` r
geom <- example_surface_geometry()
laplacian(geom)
#> 4 x 4 sparse Matrix of class "dgCMatrix"
#>                 
#> [1,]  3 -1 -1 -1
#> [2,] -1  3 -1 -1
#> [3,] -1 -1  3 -1
#> [4,] -1 -1 -1  3
laplacian(geom, normalized = TRUE)
#> 4 x 4 sparse Matrix of class "dgCMatrix"
#>                                                 
#> [1,]  1.0000000 -0.3333333 -0.3333333 -0.3333333
#> [2,] -0.3333333  1.0000000 -0.3333333 -0.3333333
#> [3,] -0.3333333 -0.3333333  1.0000000 -0.3333333
#> [4,] -0.3333333 -0.3333333 -0.3333333  1.0000000
```
