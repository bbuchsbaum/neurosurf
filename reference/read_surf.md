# Read Surface Data from a File

This function reads surface data from a file in one of the supported
formats.

## Usage

``` r
read_surf(
  surface_name,
  surface_data_name = NULL,
  colind = NULL,
  nodeind = NULL
)
```

## Arguments

- surface_name:

  the name of the file containing the surface geometry.

- surface_data_name:

  the name of the file containing the values to be mapped to the surface
  (optional).

- colind:

  the columns/samples to load (optional), only if `surface_data_name` is
  not `NULL`

- nodeind:

  the subset of node indices to load

## Value

an instance of the class:
[`SurfaceGeometry`](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceGeometry-class.md)
or
[`NeuroSurface`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurface-class.md)
or
[`NeuroSurfaceVector`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurfaceVector-class.md)

## Details

The function supports reading surface data from various formats
including:

- Freesurfer ASCII (.asc)

- Freesurfer binary

- GIFTI (.gii)

- AFNI 1D dataset (.1D.dset)

- NIML Surface Dataset (.niml.dset), as text or as little- or big-endian
  binary

The format is determined automatically from the file extension. A file
with none of these extensions, such as `lh.white`, is read as a
FreeSurfer binary triangle surface.

FreeSurfer binary surfaces keep the coordinates stored in the file,
which are relative to the centre of the source volume. When the file
records that volume's geometry, the transform to scanner RAS is stored
in
[`surf_to_world`](https://bbuchsbaum.github.io/neurosurf/reference/surf_to_world-methods.md),
and
[`vol_to_surf`](https://bbuchsbaum.github.io/neurosurf/reference/vol_to_surf.md)
applies it. Otherwise the transform is the identity.

When data are loaded, `indices()` of the result lists every vertex
present in the data file, including vertices whose value is zero or
missing. In a `NeuroSurfaceVector`, the rows of vertices absent from the
file are zero.

## Examples

``` r
# \donttest{
# Find the path to the example surface file in the package
surf_file <- system.file("extdata", "std.8_lh.smoothwm.asc", package = "neurosurf")

# Check if the file exists
if (file.exists(surf_file)) {
  # Read the surface geometry (returns SurfaceGeometry for geometry-only files)
  surf <- read_surf(surf_file)

  # Display basic information about the surface
  print(surf)

  # Get vertex coordinates
  head(coords(surf))
}
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_lh.smoothwm.asc
#> 
#>  SurfaceGeometry 
#> 
#>   Basic Information: 
#>   Hemisphere: left
#>   Vertices:   642
#>   Faces:      1,280
#>   Edges:      1,920
#> 
#>  Geometry Metrics: 
#>   Euler Characteristic: 2
#>   Genus:               0
#>   Surface Area:        53,137 mm^2
#>   Avg Edge Length:     10.3 mm
#> 
#>           [,1]       [,2]       [,3]
#> [1,] -32.43124  -5.756156 -26.852390
#> [2,] -38.78497  10.942583  52.546612
#> [3,] -26.23813 -35.324768  58.413246
#> [4,] -29.04933 -73.917900 -10.296215
#> [5,] -39.65442  20.463083   9.974921
#> [6,] -44.23693 -70.911591  28.850304
# }
```
