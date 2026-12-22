# Map Values for NeuroSurface with List Lookup

Map Values for NeuroSurface with List Lookup

## Usage

``` r
# S4 method for class 'NeuroSurface,list'
map_values(x, lookup)
```

## Arguments

- x:

  a `NeuroSurface` object

- lookup:

  a list of single replacement values. If the list is named, each name
  is the data value to replace, as in `list("5" = 1, "7" = 2)`. If it is
  unnamed, the first element replaces 1, the second replaces 2, and so
  on. Data values without a match become 0.

## Value

A `NeuroSurface` object with remapped values
