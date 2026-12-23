# Publication-quality surface figures

You have a value at every cortical vertex, such as a *t* or *z*
statistic, thickness or connectivity, and need a static figure for a
paper.
[`surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_figure.md)
draws both hemispheres from several views with one colour scale, and
[`write_surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_figure.md)
saves the result as a PNG:

![Four views of inflated grey hemispheres, left and right, lateral and
medial. Red clusters lie in parietal and frontal cortex and blue
clusters in temporal and posterior cingulate cortex, with a colour key
from -4 to 4 that has a gap between -1.5 and
1.5.](surface-figures_files/figure-html/show-four-views-1.-cpu-four-views.png)

The figure this vignette builds: fsaverage5 inflated surfaces, lateral
(top) and medial (bottom) views. \|*z*\| \< 1.5 is not coloured, and
colour fades in over the next 0.25.

The renderer needs no OpenGL and no browser, so the same code gives the
same figure on a laptop, on a cluster and in continuous integration.

## What do you need?

- **A surface to draw on**, one per hemisphere. Inflated surfaces show
  the sulci as well as the gyri.
- **One value per vertex** for each hemisphere.
- **Sulcal depth or curvature** for the grey anatomy. Take it from the
  same subject or template; curvature computed on the inflated surface
  does not show the folds.
- **A cortex mask**, one logical value per vertex, to keep colour off
  the medial wall.

The package includes all of these except the values for the fsaverage5
template, which has 10,242 vertices per hemisphere:

``` r

library(neurosurf)

inflated <- load_fsaverage("fsaverage5", "inflated")
white <- load_fsaverage("fsaverage5", "white")
sulc <- load_fsaverage_sulc("fsaverage5")
cortex <- load_fsaverage_cortex("fsaverage5")
```

Smooth clusters stand in for your statistic. Each has its peak at the
vertex nearest a white-surface coordinate and falls off with
straight-line distance on the inflated surface:

``` r

cluster <- function(hemi, centre, peak, width) {
  seed <- find_nearest_vertex(white[[hemi]], centre)
  xyz <- t(coords(inflated[[hemi]]))
  peak * exp(-colSums((xyz - xyz[, seed])^2) / (2 * width^2))
}
example_statistic <- function(hemi, side, peaks) {
  cluster(hemi, c(45 * side, -60, 20), peaks[1], 12) +   # inferior parietal
    cluster(hemi, c(40 * side, 20, 30), peaks[2], 9) +   # middle frontal
    cluster(hemi, c(55 * side, -20, 0), peaks[3], 8) +   # superior temporal
    cluster(hemi, c(5 * side, -46, 22), peaks[4], 11)    # posterior cingulate
}

z <- list(
  lh = example_statistic("lh", -1, c(4, 3, -3.5, -3)),
  rh = example_statistic("rh", 1, c(3, 3.5, -2.5, -3.5))
)
```

## How do you draw the whole figure?

Choose the threshold and the colour limits from your analysis, and state
both in the caption. Every panel uses the same ones:

``` r

figure <- surface_figure(
  lh = inflated$lh,
  rh = inflated$rh,
  values = z,
  anatomy = sulc,
  cortex_mask = cortex,
  views = c("lateral", "medial"),
  threshold = 1.5,
  limits = c(-4, 4),
  alpha_ramp = 0.25,
  legend_title = "z"
)
```

Values between -1.5 and 1.5 are not coloured. `alpha_ramp` fades colour
in just above the threshold, over 0.25 here, so that cluster edges look
smooth; the colour key shows the same fade.

Draw the figure on the current graphics device, or save it:

``` r

plot(figure)
write_surface_figure(figure, "figure-1.png")
```

`panel_width` and `panel_height` set the size of each view in pixels.
For one-sided maps, use `tail = "positive"` or `tail = "negative"`.
Views can also be `"dorsal"` and `"ventral"`.

## How do you draw one view, or your own layout?

[`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
draws a single view, and
[`surface_panels()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_panels.md)
arranges one or more of them in a row with a colour key:

``` r

lateral <- render_surface_rgba(
  inflated$lh,
  vertex_values = z$lh,
  anatomy_metric = sulc$lh,
  cortex_mask = cortex$lh,
  camera = "lateral",
  threshold = 1.5,
  limits = c(-4, 4),
  alpha_ramp = 0.25
)
surface_panels(lateral, labels = NULL, legend_title = "z")
```

![Lateral view of the inflated left hemisphere with red parietal and
frontal clusters, a blue temporal cluster and a colour key from -4 to
4.](surface-figures_files/figure-html/render-one-view-1.png)

Left hemisphere, lateral view. \|*z*\| \< 1.5 is not coloured.

[`write_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_rgba.md)
saves a single view without a key.

## How are values turned into colours?

Values are interpolated across each triangle first, and the threshold
and palette are applied afterwards. The edge of a cluster can therefore
cross a triangle instead of following the mesh. Coarse meshes are
subdivided for drawing, which leaves the original vertex values
unchanged; turn this off with `subdivide = FALSE`.

Lighting shows the shape of the cortex, with only a small effect on the
colours of the map. A thin grey line outlines the brain against the
background. `lighting = FALSE` and `outer_contour = FALSE` turn these
off.

By default each view is seen exactly side-on, from above and so on.
`camera_mode = "presentation"` tilts it slightly.

## How do you treat the medial wall?

The medial wall is not cortex, so it should never carry a statistic.
Triangles that touch a vertex outside `cortex_mask` are not coloured. In
the medial view above, the posterior cingulate cluster stops at that
boundary.

`medial_wall` controls how the wall itself is drawn:

``` r

settings <- c("shade", "mask", "outline")
medial <- lapply(settings, function(setting) {
  render_surface_rgba(
    inflated$lh, z$lh, anatomy_metric = sulc$lh,
    camera = "medial", threshold = 1.5, limits = c(-4, 4),
    cortex_mask = cortex$lh, medial_wall = setting,
    width = 480, height = 300
  )
})
surface_panels(medial, labels = settings, legend_title = "z")
```

![Three medial views of the left hemisphere with a blue posterior
cingulate cluster. The medial wall is grey in the first, cut out in the
second and outlined in black in the
third.](surface-figures_files/figure-html/cortex-mask-panels-1.png)

Left medial view of the same map with each setting of medial_wall.

For an individual subject, FreeSurfer lists the cortical vertices in
`lh.cortex.label` and `rh.cortex.label`. Its vertex numbers start at 0,
so add 1 to make a mask:

``` r

label <- read.table("lh.cortex.label", skip = 2)
mask <- nodes(white_surface) %in% (label[[1]] + 1)
```

An atlas label of 0 is not a safe substitute, because some atlases also
use it for unassigned cortex.

## How do you start from a volume?

[`vol_to_surf()`](https://bbuchsbaum.github.io/neurosurf/reference/vol_to_surf.md)
samples a volume between the white and pial surfaces. This call
interpolates at five depths and averages them, without smoothing. It
needs your own subject’s surfaces and image, so it is not run here:

``` r

mapped <- vol_to_surf(
  white_surface,
  pial_surface,
  statistic_volume,
  sampling = "thickness",
  interpolation = "linear",
  depth = seq(0.1, 0.9, length.out = 5),
  aggregate = "mean",
  surface_smooth_fwhm = 0,
  fill = NA
)
```

Vertices that the image does not cover get the value of `fill`. The
default is 0, which later analyses would treat as data; `NA` marks them
as missing.

Set `surface_smooth_fwhm` to smooth along the surface, in mm. For label
volumes, use `interpolation = "nearest"` with `aggregate = "mode"`, so
that labels are never averaged.

## Which function draws what you need?

| You want | Use |
|----|----|
| A finished static figure with several views and one colour key | [`surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_figure.md), then [`write_surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_figure.md) |
| One view, or a layout of your own | [`render_surface_rgba()`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md) and [`surface_panels()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_panels.md) |
| To rotate a map on your desktop during analysis | [`view_surface()`](https://bbuchsbaum.github.io/neurosurf/reference/view_surface.md) |
| An interactive figure in an HTML report or Shiny app | [`surfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md); see [`vignette("interactive-surfaces")`](https://bbuchsbaum.github.io/neurosurf/articles/interactive-surfaces.md) |

Two companion packages use the same renderer. `neuroatlas::plot_brain()`
adds atlas masks, labels and orientation marks, and
`neuromosaic::surf_montage()` starts from a statistic volume.

## Next steps

- [`vignette("interactive-surfaces")`](https://bbuchsbaum.github.io/neurosurf/articles/interactive-surfaces.md)
  builds interactive viewers with
  [`surfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md).
- [Displaying surfaces with
  RGL](https://bbuchsbaum.github.io/neurosurf/articles/displaying-surfaces.html)
  explores surfaces from an R session.
- [`?surface_figure`](https://bbuchsbaum.github.io/neurosurf/reference/surface_figure.md),
  [`?render_surface_rgba`](https://bbuchsbaum.github.io/neurosurf/reference/render_surface_rgba.md)
  and
  [`?vol_to_surf`](https://bbuchsbaum.github.io/neurosurf/reference/vol_to_surf.md)
  list every option.
