# Introduction to neurosurf data structures

A cortical surface is a mesh of vertices joined by triangles, and
surface data are values attached to those vertices. This vignette reads
a surface, attaches a map to it and draws it, then looks at the three
classes that hold the pieces:

| Class | Holds |
|----|----|
| `SurfaceGeometry` | One hemisphere’s mesh |
| `NeuroSurface` | A mesh and one value per vertex |
| `NeuroSurfaceVector` | A mesh and several values per vertex, such as a time series |

## Read a surface, attach data and draw it

[`read_surf_geometry()`](https://bbuchsbaum.github.io/neurosurf/reference/read_surf_geometry.md)
reads a mesh. The package ships a small left hemisphere with 642
vertices, so nothing needs downloading:

``` r

library(neurosurf)

surface_file <- system.file("extdata", "std.8_lh.smoothwm.asc",
                            package = "neurosurf")
lh <- read_surf_geometry(surface_file)
```

Your own values would come from an analysis. Here a smooth cluster
stands in for them: it peaks at 4 at one parietal vertex and falls off
with geodesic distance, the distance travelled along the surface.

``` r

peak <- find_nearest_vertex(lh, c(-45, -60, 30))
distance <- geodesic_distances(lh, sources = peak, targets = nodes(lh))
z <- NeuroSurface(lh, indices = nodes(lh),
                  data = 4 * exp(-distance^2 / (2 * 15^2)))
```

[`surface_figure()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_figure.md)
draws the values over the folds. Values below the threshold are left
grey:

``` r

figure <- surface_figure(
  lh = lh, values = values(z), anatomy = curvature(lh), views = "lateral",
  threshold = 1, tail = "positive", limits = c(0, 4), legend_title = "z"
)
plot(figure)
```

![Lateral view of a grey folded left hemisphere with one red cluster in
the parietal lobe; a colour key runs from 1 to
4.](introduction-to-neurosurf_files/figure-html/quick-figure-1.png)

The example map on the left hemisphere, lateral view. Values below 1 are
not coloured.

The rest of this vignette takes the objects apart.

## `SurfaceGeometry`: the mesh

Printing a geometry summarises it:

``` r

lh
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
```

It has four parts:

- **`mesh`**: the vertex coordinates and triangles, as a `mesh3d` object
  from the rgl package.
- **`graph`**: an `igraph` object with one node per vertex and one edge
  per mesh edge. Neighbourhoods and geodesic distances come from it.
- **`hemi`**: the hemisphere, `"lh"` or `"rh"`.
- **`surf_to_world`**: the transform from the surface’s coordinates to
  scanner coordinates. It is the identity unless the file supplies one.

Use the accessor functions to get at them:

``` r

length(nodes(lh))      # number of vertices
#> [1] 642
head(coords(lh), 3)    # x, y and z of the first three
#>           [,1]       [,2]      [,3]
#> [1,] -32.43124  -5.756156 -26.85239
#> [2,] -38.78497  10.942583  52.54661
#> [3,] -26.23813 -35.324768  58.41325
head(faces(lh), 3)     # the vertices of the first three triangles
#>      [,1] [,2] [,3]
#> [1,]   27    1   13
#> [2,]   34   27   13
#> [3,]   27   34   28

g <- neurosurf::graph(lh)
c(nodes = igraph::vcount(g), edges = igraph::ecount(g))
#> nodes edges 
#>   642  1920
```

[`read_surf_geometry()`](https://bbuchsbaum.github.io/neurosurf/reference/read_surf_geometry.md)
reads FreeSurfer surfaces, both binary (`lh.white`, `lh.pial`) and ASCII
(`.asc`), and GIFTI (`.gii`).

## `NeuroSurface`: one value per vertex

A `NeuroSurface` holds a geometry, the values in `data`, and in
`indices` the vertex that each value belongs to:

``` r

z
#> 
#>  NeuroSurface  
#> 
#>   Geometry & Data Mapping: 
#>   Hemisphere:       left
#>   Total Vertices:   642
#>   Vertices w/ Data: 642
#> 
#>   Data Summary: 
#>   Min:    1.598e-34
#>   Median: 9.935e-09
#>   Mean:   0.1306
#>   Max:    4
```

``` r

head(values(z))
#> [1] 3.469452e-17 3.714030e-13 3.319658e-04 5.856271e-06 5.750386e-11
#> [6] 2.544864e+00
head(indices(z))
#> [1] 1 2 3 4 5 6
identical(geometry(z), lh)
#> [1] TRUE
```

The values need not cover the whole surface. Data files often list only
some vertices, and `indices` records which. This example writes such a
file, in AFNI’s `.1D.dset` format, and reads it back with its geometry:

``` r

set.seed(1)
some <- NeuroSurface(lh, indices = sample(nodes(lh), 500),
                     data = rnorm(500))
stem <- file.path(tempdir(), "example")
write_surf_data(some, stem, hemi = "lh")

loaded <- read_surf(surface_file, paste0(stem, "_lh.1D.dset"))
loaded
#> 
#>  NeuroSurface  
#> 
#>   Geometry & Data Mapping: 
#>   Hemisphere:       left
#>   Total Vertices:   642
#>   Vertices w/ Data: 500
#> 
#>   Data Summary: 
#>   Min:    -2.875
#>   Median: -0.06151
#>   Mean:   -0.01223
#>   Max:    3.266
```

Of the 642 vertices, 500 have data. Because the values are stored in the
order of `indices`, find a vertex by its index and not by its position
in the data:

``` r

vertex <- indices(some)[1]
c(position = 1, vertex = vertex)
#> position   vertex 
#>        1      129
c(written = values(some)[1],
  read = values(loaded)[match(vertex, indices(loaded))])
#>    written       read 
#> -0.6086685 -0.6086685
```

Node numbers in AFNI files start at 0 and in R at 1.
[`write_surf_data()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surf_data.md)
and
[`read_surf()`](https://bbuchsbaum.github.io/neurosurf/reference/read_surf.md)
convert between them.

[`read_surf()`](https://bbuchsbaum.github.io/neurosurf/reference/read_surf.md)
and
[`read_surf_data()`](https://bbuchsbaum.github.io/neurosurf/reference/read_surf_data.md)
read values from AFNI `.1D.dset` and `.niml.dset` files. For other
formats, read the values with another package and pass them to
[`NeuroSurface()`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurface.md).
For a GIFTI map, for example:

``` r

map <- gifti::readgii("lh.func.gii")
NeuroSurface(lh, indices = nodes(lh), data = as.numeric(map$data[[1]]))
```

[`as_surface_vector()`](https://bbuchsbaum.github.io/neurosurf/reference/as_surface_vector.md)
converts CIFTI data.

## `NeuroSurfaceVector`: several values per vertex

A `NeuroSurfaceVector` holds a matrix with one row for every vertex of
the mesh and one column per measurement, for example time points,
subjects or contrasts. If only some vertices have data, `indices` says
which rows hold it. Here the three columns are the vertex coordinates:

``` r

xyz <- NeuroSurfaceVector(lh, indices = nodes(lh), mat = coords(lh))
xyz
#> 
#>  NeuroSurfaceVector  
#> 
#>   Geometry & Data Mapping: 
#>   Hemisphere:       left
#>   Total Vertices:   642
#>   Vertices w/ Data: 642
#> 
#>   Data Matrix Information: 
#>   Number of Vectors: 3
#>   Data Dimensions:   [642 rows x 3 cols]
#>   Matrix Class:      dgeMatrix
```

``` r

dim(as.matrix(xyz))
#> [1] 642   3
series(xyz, 10)     # all the values at vertex 10
#> 3 x 1 Matrix of class "dgeMatrix"
#>            [,1]
#> [1,] -48.594086
#> [2,] -23.064110
#> [3,]  -8.115485
head(xyz[[2]])      # the second column
#> [1]  -5.756156  10.942583 -35.324768 -73.917900  20.463083 -70.911591
```

Each column is a map on the same mesh, so one panel per column is a
natural way to look at it. These values are positions, not effects, so
they get a sequential palette, and each column is rescaled to run from 0
to 1:

``` r

cameras <- c("dorsal", "lateral", "lateral")
panels <- lapply(1:3, function(j) {
  v <- xyz[[j]]
  render_surface_rgba(lh, (v - min(v)) / diff(range(v)),
                      camera = cameras[j], tail = "positive",
                      limits = c(0, 1), palette = viridisLite::viridis(256),
                      width = 480, height = 340)
})
surface_panels(panels, legend = FALSE,
               labels = c("x: left to right", "y: back to front",
                          "z: bottom to top"))
```

![Three views of the left hemisphere coloured from purple to yellow: x
increases towards the midline, y towards the front and z towards the
top.](introduction-to-neurosurf_files/figure-html/show-neurosurfacevector-1.png)

The three columns on the left hemisphere: x from above (front of the
brain at the top), y and z from the side (front at the left). Dark
purple is each column’s minimum and yellow its maximum.

## Classes that carry their own colours

Three classes extend `NeuroSurface` with display settings, which
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) uses:

- `LabeledNeuroSurface` holds a label and a colour for each region, for
  atlases and parcellations.
- `ColorMappedNeuroSurface` holds a colour map, a data range and a
  threshold.
- `VertexColoredNeuroSurface` holds one colour per vertex.

## Next steps

- [`vignette("analysing-surfaces")`](https://bbuchsbaum.github.io/neurosurf/articles/analysing-surfaces.md)
  smooths, tests and clusters maps, and runs a searchlight.
- [`vignette("surface-figures")`](https://bbuchsbaum.github.io/neurosurf/articles/surface-figures.md)
  makes static figures for papers.
- [`vignette("interactive-surfaces")`](https://bbuchsbaum.github.io/neurosurf/articles/interactive-surfaces.md)
  puts interactive viewers in reports and Shiny apps.
- [Displaying surfaces with
  RGL](https://bbuchsbaum.github.io/neurosurf/articles/displaying-surfaces.html)
  explores surfaces from an R session.
