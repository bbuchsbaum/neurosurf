# Interactive surface viewers for reports and apps

[`surfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md)
puts a brain that readers can turn and zoom into an R Markdown or Quarto
report or a Shiny app. This vignette builds one viewer that shows both
hemispheres and lets the reader switch between two maps, then adds a
reference region, saves the viewer as a web page and updates it from
Shiny.

## What do you need?

A viewer is described by a *scene*: a surface for each hemisphere and
one or more maps, called layers, with one value per vertex. This example
uses the bundled fsaverage5 template, so it runs offline:

``` r

library(neurosurf)

inflated <- load_fsaverage("fsaverage5", "inflated")
white <- load_fsaverage("fsaverage5", "white")
sulc <- load_fsaverage_sulc("fsaverage5")
cortex <- load_fsaverage_cortex("fsaverage5")

# Grey anatomy, lighter on gyri. FreeSurfer's sulc is positive in sulci, so
# it is negated; the factor keeps the greys soft.
anatomy <- list(
  left = 0.2 * normalize_surface_anatomy(-sulc$lh, "continuous"),
  right = 0.2 * normalize_surface_anatomy(-sulc$rh, "continuous")
)
```

Two made-up *z* maps stand in for your results. Each is a sum of smooth
clusters, placed at white-surface coordinates, that fall off with
straight-line distance on the inflated surface:

``` r

clusters <- function(hemi, centres, peaks, width = 12) {
  xyz <- t(coords(inflated[[hemi]]))
  Reduce(`+`, Map(function(centre, peak) {
    seed <- find_nearest_vertex(white[[hemi]], centre)
    peak * exp(-colSums((xyz - xyz[, seed])^2) / (2 * width^2))
  }, centres, peaks))
}

memory <- list(
  left = clusters("lh", list(c(-45, -60, 20), c(-40, 20, 30), c(-55, -20, 0)),
                  c(4, 3, -3.5)),
  right = clusters("rh", list(c(45, -60, 20), c(40, 20, 30), c(55, -20, 0)),
                   c(3.5, 2.5, -2.8))
)
# A right-hand movement: left motor cortex responds most
motor <- list(
  left = clusters("lh", list(c(-38, -22, 56), c(-10, -60, 50)), c(4.5, -3)),
  right = clusters("rh", list(c(38, -22, 56), c(10, -60, 50)), c(-2.2, -3))
)
```

## How do you build a viewer with several maps?

Describe each map with
[`surface_layer()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_layer.md):

``` r

z_layer <- function(name, values, title) {
  surface_layer(
    name, values,
    colormap = surface_palette("two_sided", limits = c(-5, 5), threshold = 2),
    limits = c(-5, 5),
    threshold = c(-2, 2),
    magnitude_opacity = list(low = 2, high = 2.6),
    units = "z",
    legend = list(title = title)
  )
}
```

- `threshold` hides values between -2 and 2 and marks the gap in the
  colour key. Pass the unthresholded values, and keep `NA` for missing
  data.
- `magnitude_opacity` fades colour in between 2 and 2.6, so that cluster
  edges look smooth.
- [`surface_palette()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_palette.md)
  gives the same colours as
  [`surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_figure.md),
  so interactive and static figures match.

Then put the surfaces and layers in a scene, and display it:

``` r

scene <- surface_scene(
  left = inflated$lh,
  right = inflated$rh,
  curvature = anatomy,
  layers = list(
    z_layer("memory", memory, "Memory contrast"),
    z_layer("motor", motor, "Motor contrast")
  ),
  selected_layer = "memory",
  preset = "report",
  mode = "report",
  fallback = "Inflated cortical surfaces with two thresholded z maps.",
  alt_text = paste(
    "Inflated left and right cortical surfaces showing a selectable",
    "thresholded z map, blue negative and red positive, |z| above 2."
  )
)
```

``` r

surfwidget(scene, width = "100%", height = "420px")
```

Inflated cortical surfaces with two thresholded z maps.

The menu switches maps, the buttons choose a view, and PNG saves the
current picture. Drag to rotate, scroll or pinch to zoom, and right-drag
to pan. Both maps share one copy of the surfaces, so adding a map adds
little to the size of the report.

Both text arguments are required. Readers see `fallback` when JavaScript
or WebGL is unavailable, and in print. `alt_text` describes the figure
to screen readers.

## How do you show a reference region under the maps?

Give a layer `role = "reference"` and a colour. Its values are 1 inside
the region and 0 outside. This region is every vertex within 18 mm of a
point in the intraparietal sulcus, measured along the white surface:

``` r

disc <- function(surface, centre, radius = 18) {
  seed <- find_nearest_vertex(surface, centre)
  as.numeric(geodesic_distances(surface, seed, nodes(surface)) <= radius)
}
region <- list(left = disc(white$lh, c(-30, -55, 45)),
               right = disc(white$rh, c(30, -55, 45)))
reference <- surface_layer(
  "reference", region, role = "reference", color = "#238b45",
  opacity = 0.4, legend = list(title = "Intraparietal region")
)
reference_scene <- surface_scene(
  left = inflated$lh, right = inflated$rh, curvature = anatomy,
  layers = c(scene@layers, list(reference)),
  preset = "report",
  fallback = "Bilateral z maps over an intraparietal region.",
  alt_text = "Thresholded z maps over a green intraparietal region."
)
```

``` r

surfwidget(reference_scene, width = "100%", height = "420px")
```

The region stays under whichever map is selected, and has its own
checkbox, opacity slider and colour swatch. To keep this page small, the
same arrangement is shown here as a static figure:

``` r

image <- render_surface_rgba(
  inflated$lh, memory$left, anatomy_metric = sulc$lh,
  cortex_mask = cortex$lh,
  threshold = 2, limits = c(-5, 5), alpha_ramp = 0.6,
  reference = list(
    id = "reference", label = "Intraparietal region",
    mask = region$left, color = "#238b45", opacity = 0.4
  )
)
surface_panels(image, labels = NULL, legend_title = "z",
               references = c("Intraparietal region" = "#238b45"))
```

![Lateral view of the inflated left hemisphere with a green region in
the intraparietal sulcus, red parietal and frontal clusters and a blue
temporal
cluster.](interactive-surfaces_files/figure-html/static-reference-1.png)

Left hemisphere, lateral view: the intraparietal region (green) under
the memory *z* map.

## How do you choose the appearance and the controls?

`preset` sets the appearance and `mode` sets the controls:

| Setting | What you get |
|----|----|
| `preset = "report"` | Soft greys on a light grey panel, for reading on screen |
| `preset = "paper-light"` | A white background and stronger folds, for print |
| `mode = "report"` | The toolbar shown above, and a fixed starting view |
| `mode = "viewer"` | A brain to rotate, without a toolbar |

## How do you save a viewer as a web page?

[`write_surface_scene()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_scene.md)
writes the scene as a page that works without R and loads nothing from
other websites:

``` r

# One file to send to a colleague
write_surface_scene(scene, "surface-report", self_contained = TRUE)

# A folder for a website: index.html, the viewer and the data
write_surface_scene(scene, "surface-site", self_contained = FALSE)
```

The single file opens straight from disk. The folder has to be on a web
server; opened from disk, its page shows only the fallback text.

To place the viewer in a page of your own and control it from
JavaScript, see [Embedding a surface viewer in a web
page](https://bbuchsbaum.github.io/neurosurf/articles/embedding-surfaces.html).

## How do you look at one map quickly?

[`surfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md)
also accepts a `SurfaceGeometry` or a `NeuroSurface`, without a scene.
The `update` functions change the widget before it is shown:

``` r

surface <- NeuroSurface(inflated$lh, nodes(inflated$lh), memory$left)
widget <- surfwidget(surface, curvature = anatomy$left, irange = c(-5, 5))
widget <- updateThreshold(widget, -2, 2)
```

``` r

widget
```

[`updateVertexColors()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-shiny.md)
replaces the map with colours you choose, one per vertex. `NA` leaves
the anatomy showing:

``` r

painted <- updateVertexColors(
  widget, ifelse(region$left == 1, "#238b45", NA)
)
```

## How do you update a viewer from Shiny?

Use
[`surfwidgetOutput()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-shiny.md)
and
[`renderSurfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-shiny.md)
as for any other widget. To change a viewer that is already on the page,
call
[`updateSurfwidgetConfig()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-shiny.md).
The brain is not redrawn from scratch, so it keeps the view the user has
turned it to:

``` r

library(shiny)

ui <- fluidPage(
  sliderInput("threshold", "Hide |z| below", min = 0, max = 4, value = 2,
              step = 0.1),
  surfwidgetOutput("brain", height = "420px")
)

server <- function(input, output, session) {
  # Starts with the threshold of 2 set above
  output$brain <- renderSurfwidget(widget)

  observeEvent(input$threshold, ignoreInit = TRUE, {
    updateSurfwidgetConfig(session, "brain", list(
      thresh = c(-input$threshold, input$threshold)
    ))
  })
}

shinyApp(ui, server)
```

`irange`, `colorMap`, `alpha` and `vertexColors` can be changed in the
same way. An update sent before Shiny has put the widget on the page is
lost, which is why the starting threshold is set in the widget and
`ignoreInit = TRUE` skips the first one.

## Next steps

- [`vignette("surface-figures")`](https://bbuchsbaum.github.io/neurosurf/articles/surface-figures.md)
  makes static figures for papers.
- [Displaying surfaces with
  RGL](https://bbuchsbaum.github.io/neurosurf/articles/displaying-surfaces.html)
  explores surfaces from an R session.
- [`vignette("introduction-to-neurosurf")`](https://bbuchsbaum.github.io/neurosurf/articles/introduction-to-neurosurf.md)
  introduces `SurfaceGeometry`, `NeuroSurface` and the other data
  classes.
