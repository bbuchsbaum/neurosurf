# Arithmetic Operations for NeuroSurfaceVector Objects

Arithmetic Operations for NeuroSurfaceVector Objects

## Usage

``` r
# S4 method for class 'NeuroSurfaceVector,NeuroSurfaceVector'
Arith(e1, e2)

# S4 method for class 'NeuroSurfaceVector,numeric'
Arith(e1, e2)

# S4 method for class 'numeric,NeuroSurfaceVector'
Arith(e1, e2)

# S4 method for class 'NeuroSurfaceVector,NeuroSurface'
Arith(e1, e2)
```

## Arguments

- e1:

  NeuroSurfaceVector object or numeric value

- e2:

  NeuroSurfaceVector object or numeric value

## Value

NeuroSurfaceVector object with arithmetic operation results

## Details

A numeric operand must have length 1, one value per vertex (applied to
every column), or one value per element of the data matrix.
