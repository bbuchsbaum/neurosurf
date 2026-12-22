# Map CIFTI cortex samples onto a surface mesh

Converts samples for one CIFTI cortical hemisphere into a
[NeuroSurfaceVector](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurfaceVector.md).
CIFTI vertex indices are file-native and zero-based; the returned
`indices` are the corresponding one-based mesh-node indices. Data are
stored in mesh-node order, with `NA` at vertices not sampled by the
CIFTI image.

## Usage

``` r
as_surface_vector(x, hemi, mesh, maps = NULL)
```

## Arguments

- x:

  A `CiftiImage` returned by `neuroim2::read_cifti()`.

- hemi:

  One of `"left"` or `"right"` (short forms `"L"`, `"R"`, `"lh"` and
  `"rh"` are accepted).

- mesh:

  A
  [SurfaceGeometry](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceGeometry.md)
  for the requested hemisphere.

- maps:

  Optional one-based CIFTI measurement indices, forwarded to
  `neuroim2::cifti_values()`. `NULL` selects every measurement.

## Value

A
[NeuroSurfaceVector](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurfaceVector.md).
Its rows are in one-based `mesh` node order; its columns are the
selected CIFTI measurements.

## Details

The CIFTI surface model identifies vertex numbers, but it does not
establish a spatial registration. The caller must supply the matching
mesh in the same vertex numbering and registration. When the CIFTI model
records a total vertex count, it must equal the mesh count. A recorded
left/right mesh hemisphere must also match `hemi`.

This adapter requires a version of neuroim2 that exports `read_cifti()`,
`cifti_axes()` and `surface_values()`. The reader is available from the
[neuroim2 R-universe
repository](https://bbuchsbaum.r-universe.dev/neuroim2). To install it,
run
`install.packages("neuroim2", repos = c("https://bbuchsbaum.r-universe.dev", "https://cloud.r-project.org"))`.

## Examples

``` r
# Replace these with your own CIFTI file and the matching left-cortex mesh.
cifti_file <- "contrast.dscalar.nii"
mesh_file <- "sub-01_hemi-L_midthickness.surf.gii"
has_reader <- "surface_values" %in% getNamespaceExports("neuroim2")
if (has_reader && file.exists(cifti_file) && file.exists(mesh_file)) {
  x <- getExportedValue("neuroim2", "read_cifti")(cifti_file)
  left_values <- as_surface_vector(x, "left", read_surf_geometry(mesh_file))
}
```
