# Arithmetic Operations for NeuroSurface Objects

Arithmetic Operations for NeuroSurface Objects

## Usage

``` r
# S4 method for class 'NeuroSurface,NeuroSurface'
Arith(e1, e2)

# S4 method for class 'NeuroSurface,numeric'
Arith(e1, e2)

# S4 method for class 'numeric,NeuroSurface'
Arith(e1, e2)

# S4 method for class 'NeuroSurface,NeuroSurfaceVector'
Arith(e1, e2)
```

## Arguments

- e1:

  the left operand

- e2:

  the right operand

## Value

NeuroSurface object with arithmetic operation results

## Details

A numeric operand must have length 1 or one value per element of the
surface's data; other lengths are an error.
