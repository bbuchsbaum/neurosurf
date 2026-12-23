# Analysing data on the surface

Neighbouring points in a volume can lie on opposite banks of a sulcus.
On the surface, neighbours are neighbours along the cortex, so
smoothing, clusters and searchlights follow the anatomy. This vignette
analyses a small group study on the surface:

1.  smooth each subject’s map;
2.  test the group effect at every vertex;
3.  find the clusters that are larger than chance would produce;
4.  average the data in a region;
5.  search the cortex for local patterns.

The data are simulated, so we know the right answer and can check each
step against it.

## The data

Each of 20 subjects has a contrast map on the left hemisphere of
fsaverage5. There is a real effect of 0.35 within 15 mm of a parietal
vertex, measured along the white surface, and independent noise with a
standard deviation of 1 everywhere:

``` r

library(neurosurf)

white <- load_fsaverage("fsaverage5", "white")$lh
mask <- load_fsaverage_cortex("fsaverage5")$lh
cortex <- which(mask)            # vertices that are not medial wall

centre <- find_nearest_vertex(white, c(-45, -60, 30))
distance <- geodesic_distances(white, sources = centre, targets = cortex)
true_region <- distance <= 15

set.seed(1)
n_subjects <- 20
maps <- 0.35 * true_region +
  matrix(rnorm(length(cortex) * n_subjects), ncol = n_subjects)
dim(maps)
#> [1] 9354   20
```

`maps` has one row per cortical vertex and one column per subject. The
medial wall is left out from the start: `cortex` records which vertex
each row belongs to, and the functions below use it to find neighbours.

For figures, this helper draws maps on the inflated surface:

``` r

inflated <- load_fsaverage("fsaverage5", "inflated")$lh
sulc <- load_fsaverage_sulc("fsaverage5")$lh

draw <- function(maps, threshold, limits, title, tail = "two_sided") {
  panels <- lapply(maps, function(map) {
    values <- rep(NA_real_, length(nodes(white)))
    values[cortex] <- map
    render_surface_rgba(inflated, values, anatomy_metric = sulc,
                        cortex_mask = mask, threshold = threshold,
                        limits = limits, tail = tail,
                        width = 640, height = 400)
  })
  surface_panels(panels, legend_title = title)
}
```

## Smooth each map

[`smooth()`](https://bbuchsbaum.github.io/neurosurf/reference/smooth-methods.md)
replaces each value with the mean of the values within `sigma` mm along
the surface. It uses only vertices that have data, so nothing leaks in
from the medial wall:

``` r

smoothed <- apply(maps, 2, function(map) {
  values(smooth(NeuroSurface(white, indices = cortex, data = map), sigma = 8))
})
```

Leave vertices with missing values out of `indices` too. An `NA` in the
data makes every vertex within `sigma` of it `NA`.

``` r

draw(list(original = maps[, 1], smoothed = smoothed[, 1]),
     threshold = 0.5, limits = c(-2, 2), title = "contrast")
```

![Two lateral views of the left hemisphere. Before smoothing, red and
blue speckles cover the cortex; after smoothing, only small scattered
patches
remain.](analysing-surfaces_files/figure-html/smooth-figure-1.png)

One subject’s map before and after smoothing. Values between -0.5 and
0.5 are not coloured.

One subject is too noisy to show the effect.

`sigma` is a radius, not a FWHM. If your data start in a volume,
`vol_to_surf(surface_smooth_fwhm = )` smooths to a FWHM in mm instead.

## Test the group effect

Data on the surface are ordinary matrices, so any R statistics apply. A
one-sample *t* test at every vertex needs only row means:

``` r

t_statistic <- function(maps) {
  n <- ncol(maps)
  centred <- maps - rowMeans(maps)
  rowMeans(maps) / sqrt(rowSums(centred^2) / (n - 1) / n)
}
group <- NeuroSurface(white, indices = cortex, data = t_statistic(smoothed))

cutoff <- qt(0.9995, df = n_subjects - 1)    # p < 0.001, two-sided
c(cutoff = cutoff, vertices = sum(abs(values(group)) > cutoff))
#>     cutoff   vertices 
#>   3.883406 153.000000
```

## Find clusters larger than chance

With more than 9,000 tests, some vertices pass the cutoff by chance.
`conn_comp()` groups neighbouring vertices that pass into clusters:

``` r

clusters <- conn_comp(group, threshold = c(-cutoff, cutoff))
id <- values(clusters$index)       # 0 below the cutoff
sort(table(id[id > 0]), decreasing = TRUE)
#> 
#>   1   8   2   9   3   4   5   6   7  10 
#> 140   3   2   2   1   1   1   1   1   1
```

How large must a cluster be to count? If there were no effect, and the
noise were symmetric around zero, each subject’s map would be as likely
to have the opposite sign. Flipping signs at random therefore shows how
large the biggest cluster gets by chance:

``` r

largest_cluster <- function(maps) {
  map <- NeuroSurface(white, indices = cortex, data = t_statistic(maps))
  max(values(conn_comp(map, threshold = c(-cutoff, cutoff))$size))
}

null_sizes <- replicate(500, {
  signs <- sample(c(-1, 1), n_subjects, replace = TRUE)
  largest_cluster(sweep(smoothed, 2, signs, "*"))
})
size_cutoff <- floor(quantile(null_sizes, 0.95, names = FALSE)) + 1
size_cutoff
#> [1] 8
```

Fewer than 5% of the sign flips give a cluster of 8 or more vertices
anywhere, so keeping only clusters of that size limits the chance of
even one false cluster to about 5%. That covers the one hemisphere
searched here. For both, flip each subject’s sign in the two hemispheres
together and record the largest cluster in either.

Sign flips suit one-sample and paired contrasts. To compare two groups,
shuffle the group labels instead.

[`cluster_threshold()`](https://bbuchsbaum.github.io/neurosurf/reference/cluster_threshold-methods.md)
sets the smaller clusters to 0:

``` r

significant <- cluster_threshold(group, threshold = c(-cutoff, cutoff),
                                 size = size_cutoff)

kept <- setdiff(unique(id[values(significant) != 0]), 0)
do.call(rbind, lapply(kept, function(k) {
  members <- which(id == k)
  peak <- members[which.max(abs(values(group)[members]))]
  data.frame(
    vertices = length(members),
    p = (1 + sum(null_sizes >= length(members))) / (1 + length(null_sizes)),
    peak_t = round(values(group)[peak], 1),
    x = round(coords(white)[cortex[peak], 1]),
    y = round(coords(white)[cortex[peak], 2]),
    z = round(coords(white)[cortex[peak], 3])
  )
}))
#>   vertices           p peak_t   x   y  z
#> 1      140 0.001996008   16.3 -52 -56 25
```

``` r

draw(list("all clusters" = values(group), "after cluster test" = values(significant)),
     threshold = cutoff, limits = c(-10, 10), title = "t")
```

![Two lateral views of the left hemisphere. Both show a red parietal
cluster; small scattered clusters in the first are absent from the
second.](analysing-surfaces_files/figure-html/cluster-figure-1.png)

The group t map at the vertex cutoff, and after keeping only clusters
larger than chance.

The coordinates are in fsaverage (MNI305) space, which differs from
MNI152 by a few millimetres.

The one cluster that survives is the real effect. It covers 98% of the
true region and has 140 vertices where the true region has 126, because
smoothing also spreads the effect. The test says that the cluster is
larger than chance. It does not say that every vertex in it has an
effect.

## Average the data in a region

If you chose a region before looking at the data, you can test its mean
without a search.
[`SurfaceDisk()`](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceDisk.md)
takes every vertex within a radius of a point. Given a
`NeuroSurfaceVector`, it returns the data there, one row per subject.
Unlike
[`NeuroSurface()`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurface.md),
[`NeuroSurfaceVector()`](https://bbuchsbaum.github.io/neurosurf/reference/NeuroSurfaceVector.md)
needs a row for every vertex of the mesh, so the maps go into a larger
matrix first:

``` r

all_vertices <- matrix(0, length(nodes(white)), n_subjects)
all_vertices[cortex, ] <- maps
subjects <- NeuroSurfaceVector(white, indices = cortex, mat = all_vertices)

region <- SurfaceDisk(subjects, index = centre, radius = 10)
dim(values(region))
#> [1] 20 59
region_mean <- rowMeans(values(region))
t.test(region_mean)$conf.int
#> [1] 0.3017155 0.4266048
#> attr(,"conf.level")
#> [1] 0.95
```

The mean is 0.36, close to the true 0.35. This uses the unsmoothed maps,
because averaging over the region already reduces the noise. Do not
centre the region on a peak found in the same data: that picks out
favourable noise and inflates the effect.

## Search for local patterns

Two conditions can produce the same average activity and still differ in
their fine pattern. A searchlight looks for this by classifying the
conditions from the vertices around each point in turn.

These new data are one subject’s 40 trials, in four runs. Within the
same region, half of the vertices respond more to condition A and half
to B:

``` r

set.seed(7)
condition <- rep(c("A", "B"), 20)
run <- rep(1:4, each = 10)

preference <- ifelse(true_region, sample(c(-0.4, 0.4), length(cortex), TRUE), 0)
trials <- outer(ifelse(condition == "A", 1, -1), preference) +
  matrix(rnorm(40 * length(cortex)), nrow = 40)
```

[`SurfaceSearchlight()`](https://bbuchsbaum.github.io/neurosurf/reference/SurfaceSearchlight.md)
lists the vertices around each centre. The classifier assigns each trial
to the nearer of the two condition means, computed from the other three
runs:

``` r

lights <- SurfaceSearchlight(white, radius = 8, nodeset = cortex,
                             distance_type = "geodesic", as_deflist = TRUE)

accuracy <- function(x) {
  mean(vapply(1:4, function(test_run) {
    train <- run != test_run
    a <- colMeans(x[train & condition == "A", , drop = FALSE])
    b <- colMeans(x[train & condition == "B", , drop = FALSE])
    score <- x[!train, , drop = FALSE] %*% (a - b) - sum(a^2 - b^2) / 2
    mean((score > 0) == (condition[!train] == "A"))
  }, numeric(1)))
}

column <- match(nodes(white), cortex)      # vertex number to column of trials
decoded <- vapply(seq_along(cortex), function(i) {
  accuracy(trials[, column[lights[[i]]], drop = FALSE])
}, numeric(1))
```

``` r

draw(list(decoded), threshold = 0.75, limits = c(0.5, 1),
     title = "accuracy", tail = "positive")
```

![Lateral view of the left hemisphere with one cluster of high decoding
accuracy in the parietal
lobe.](analysing-surfaces_files/figure-html/searchlight-figure-1.png)

Cross-validated accuracy of the searchlight centred on each vertex.
Chance is 0.5; accuracy below 0.75 is not coloured.

Accuracy averages 0.98 in the true region and 0.51 more than 25 mm away.
The highlighted area reaches beyond the true region, because a
searchlight centred just outside it still contains informative vertices.

`distance_type = "geodesic"` measures along the surface. The default,
`"euclidean"`, measures through space and can join the two banks of a
sulcus.

To test this subject’s map, repeat the search many times with the
condition labels shuffled within runs. Each time, record the largest
cluster above a fixed accuracy, with
`conn_comp(map, threshold = c(-Inf, cutoff))`. This assumes that the
trials within a run are exchangeable. A group study needs a group-level
test instead.

## Next steps

- [`vignette("surface-figures")`](https://bbuchsbaum.github.io/neurosurf/articles/surface-figures.md)
  turns these maps into figures for a paper.
- [`vignette("interactive-surfaces")`](https://bbuchsbaum.github.io/neurosurf/articles/interactive-surfaces.md)
  puts them in a report that readers can explore.
- [`?vol_to_surf`](https://bbuchsbaum.github.io/neurosurf/reference/vol_to_surf.md)
  brings volume data to the surface.
- [`?find_roi_boundaries`](https://bbuchsbaum.github.io/neurosurf/reference/find_roi_boundaries.md)
  and
  [`?parcel_geodesic_distance_matrix`](https://bbuchsbaum.github.io/neurosurf/reference/parcel_geodesic_distance_matrix.md)
  work with atlases and parcels.
