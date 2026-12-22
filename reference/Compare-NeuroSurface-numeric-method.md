# Comparison Operations for NeuroSurface Objects

Comparison Operations for NeuroSurface Objects

## Usage

``` r
# S4 method for class 'NeuroSurface,numeric'
Compare(e1, e2)

# S4 method for class 'numeric,NeuroSurface'
Compare(e1, e2)
```

## Arguments

- e1, e2:

  a `NeuroSurface` and a numeric operand, in either order. The numeric
  operand must have length 1 or one value per element of the surface's
  data; other lengths are an error.

## Value

NeuroSurface object with comparison results
