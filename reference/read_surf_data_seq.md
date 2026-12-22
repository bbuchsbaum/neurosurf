# Read Surface Data Sequence

Load one or more surface datasets for both left and right hemispheres.

## Usage

``` r
read_surf_data_seq(leftGeometry, rightGeometry, leftDataNames, rightDataNames)
```

## Arguments

- leftGeometry:

  a
  [`SurfaceGeometry`](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceGeometry-class.md)
  instance for the left hemisphere

- rightGeometry:

  a
  [`SurfaceGeometry`](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceGeometry-class.md)
  instance for the right hemisphere

- leftDataNames:

  a `character` vector indicating names of left-hemisphere surface data
  files to be mapped to geometry.

- rightDataNames:

  a `character` vector indicating names of right-hemisphere surface data
  files to be mapped to geometry.

## Value

A
[`BilatNeuroSurfaceVector`](https://bbuchsbaum.github.io/neurosurf/reference/BilatNeuroSurfaceVector-class.md)
whose columns are the columns of the data files, in the order given. A
vertex that is present in only some of a hemisphere's files is `NA` in
the columns of the others.
