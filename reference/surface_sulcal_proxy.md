# Approximate sulcal depth from white and inflated surfaces

Estimates a FreeSurfer-style sulcal depth map as the signed displacement
between a white (or pial) surface and its inflated counterpart, measured
along the inflated surface normals after matching the two meshes'
centres and RMS radii. Positive values mark gyral crowns and negative
values sulcal fundi. Both geometries must share topology.

## Usage

``` r
surface_sulcal_proxy(white, inflated, iterations = 4L)
```

## Arguments

- white:

  Folded `SurfaceGeometry` (white or pial).

- inflated:

  Inflated `SurfaceGeometry` with the same vertices and faces.

- iterations:

  Laplacian smoothing iterations applied to the result.

## Value

A numeric vector with one value per vertex.

## Examples

``` r
inflated <- load_fsaverage_std8("inflated")$lh
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_lh.inflated.asc
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_rh.inflated.asc
white <- load_fsaverage_std8("white")$lh
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_lh.white.asc
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_rh.white.asc
summary(surface_sulcal_proxy(white, inflated))
#>    Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#> -8.5130 -2.4478 -0.7243 -0.9145  0.7049  5.8967 
```
