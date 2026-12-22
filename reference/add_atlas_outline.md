# Add an atlas outline layer to a surface plot

This helper adds an outline-only layer to an existing `"neurosurf_plot"`
object using ROI labels. It configures sensible defaults for boundary
aesthetics (including a light halo and a small depth offset) so that
atlas outlines remain legible over filled statistical maps.

## Usage

``` r
add_atlas_outline(
  x,
  labels,
  rois = NULL,
  label = "atlas",
  outline_col = "black",
  outline_lwd = 1.5,
  outline_offset = 0.5,
  outline_halo = TRUE,
  outline_halo_col = "white",
  outline_halo_lwd = NULL,
  outline_lty = c("solid", "dashed"),
  ...
)
```

## Arguments

- x:

  A `"neurosurf_plot"` object created by
  [`surface_plot`](https://bbuchsbaum.github.io/neurosurf/reference/surface_plot.md).

- labels:

  Numeric vector or list of vectors containing ROI labels for each
  vertex. If a single vector is supplied, it is split across hemispheres
  based on vertex counts.

- rois:

  Optional numeric vector of ROI ids to outline. If `NULL`, all ROIs
  present in `labels` are outlined.

- label:

  Optional character label for this outline layer.

- outline_col:

  Colour to use for ROI boundaries. Defaults to `"black"`.

- outline_lwd:

  Numeric line width for boundaries. Defaults to `1.5`.

- outline_offset:

  Numeric depth offset along surface normals to avoid z-fighting.
  Defaults to `0.5`.

- outline_halo:

  Logical; if `TRUE`, draws a thicker halo under the main line for
  better visibility. Defaults to `TRUE`.

- outline_halo_col:

  Colour for the halo. Defaults to `"white"`.

- outline_halo_lwd:

  Numeric line width for the halo. If `NULL`, slightly larger than
  `outline_lwd`.

- outline_lty:

  Line type for boundaries: `"solid"` or `"dashed"`.

- ...:

  Additional arguments passed through to
  [`add_surface_layer`](https://bbuchsbaum.github.io/neurosurf/reference/add_surface_layer.md),
  allowing fine control over line colour, width, offset, and halo
  appearance.

## Value

A modified `"neurosurf_plot"` object.

## Examples

``` r
# \donttest{
geom <- load_fsaverage_std8("inflated")$lh
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_lh.inflated.asc
#> loading /home/runner/work/_temp/Library/neurosurf/extdata/std.8_rh.inflated.asc
# Four regions along the anterior-posterior axis
regions <- as.integer(cut(coords(geom)[, 2], 4))
p <- surface_plot(geom)
p <- add_surface_layer(p, coords(geom)[, 3], label = "height")
p <- add_atlas_outline(p, regions)
length(p$layers)
#> [1] 2
# }
```
