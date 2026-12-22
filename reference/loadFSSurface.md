# load Freesurfer ascii surface

load Freesurfer ascii surface

## Usage

``` r
loadFSSurface(meta_info, surf_to_world = NULL)
```

## Arguments

- meta_info:

  instance of type `FreesurferSurfaceGeometryMetaInfo`

- surf_to_world:

  Optional 4x4 affine transformation matrix from surface (tkr-RAS)
  coordinates to world (scanner RAS) coordinates. If `NULL` (the
  default), a binary surface uses the volume geometry recorded in the
  file, when it has one, and any other surface uses the identity. ASCII
  surfaces do not record it; their transform can be computed from the
  source volume (see `mri_info --vox2ras-tkr` and `--vox2ras`).

## Value

a class of type `SurfaceGeometry`

## Details

requires rgl library

## Examples

``` r
# \donttest{
# Requires FreeSurfer surface file
# meta <- read_meta_info(FreesurferAsciiSurfaceFileDescriptor(), "lh.pial.asc")
# geom <- loadFSSurface(meta)
# }
```
