# Embedding a surface viewer in a web page

[`write_surface_scene()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_scene.md)
writes a complete page, which is enough for most reports. This article
is for developers who want the viewer inside a page of their own. It
covers what the scene contains and the JavaScript calls that display and
control it. To build scenes in R, start with
[`vignette("interactive-surfaces")`](https://bbuchsbaum.github.io/neurosurf/articles/interactive-surfaces.md).

## What is in a scene?

[`surface_scene_manifest()`](https://bbuchsbaum.github.io/neurosurf/reference/surface_scene_manifest.md)
turns a scene into the description the viewer reads: a list of surfaces,
layers and binary arrays. This one has two maps on the small bundled
template:

``` r

library(neurosurf)

std8 <- load_fsaverage_std8("inflated")
height <- list(left = coords(std8$lh)[, 3], right = coords(std8$rh)[, 3])
depth <- list(left = coords(std8$lh)[, 2], right = coords(std8$rh)[, 2])

scene <- surface_scene(
  left = std8$lh, right = std8$rh,
  layers = list(surface_layer("height", height, units = "mm"),
                surface_layer("depth", depth, units = "mm")),
  fallback = "Two maps on the std.8 inflated surfaces.",
  alt_text = "Inflated left and right hemispheres coloured by position."
)
manifest <- surface_scene_manifest(scene, asset_mode = "inline")

data.frame(
  role = vapply(manifest$assets, `[[`, character(1), "role"),
  bytes = vapply(manifest$assets, `[[`, numeric(1), "byteLength"),
  row.names = NULL
)
#>       role bytes
#> 1 vertices  7704
#> 2    faces 15360
#> 3 vertices  7704
#> 4   values  2568
#> 5   values  2568
#> 6   values  2568
#> 7   values  2568
```

Each hemisphere’s mesh is stored once, and each map adds one array of
values per hemisphere. Arrays are named by their SHA-256 digest, so
identical arrays are stored once and browsers can cache them. The viewer
checks the length and digest of each file before using it. Missing
values are stored as `NaN`.

## How do you display it?

Write the scene with `self_contained = FALSE`. The folder holds the
viewer (`surfview.embed.iife.js`), the arrays and an `index.html` to
copy from:

``` r

write_surface_scene(scene, "surface-site", self_contained = FALSE)
```

Copy the `<script type="application/json" id="surfview-manifest">`
element from that `index.html` into your page, and keep the `.bin` files
and the viewer beside the page. Then load the viewer and mount the
manifest in an element:

``` html
<div id="brain" style="height: 420px"></div>
<script src="./surfview.embed.iife.js"></script>
<script>
  const manifest = JSON.parse(
    document.getElementById("surfview-manifest").textContent
  );
  const viewer = surfview.mountSurfView(
    document.getElementById("brain"),
    manifest,
    {
      lazy: true,
      preset: "report",
      controls: true,
      baseUrl: document.baseURI,
      bilateralGroup: {
        id: "bilateral",
        leftSurfaceId: "left",
        rightSurfaceId: "right"
      }
    }
  );
  viewer.ready.then(() => viewer.setView("lateral"));
</script>
```

A scene with two hemispheres needs `bilateralGroup`, which says which
surface is which; without it the viewer does not start.
[`surfwidget()`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md)
and
[`write_surface_scene()`](https://bbuchsbaum.github.io/neurosurf/reference/write_surface_scene.md)
add it for you. The page has to be on a web server, because browsers do
not load the `.bin` files from disk.

## How do you control it?

`mountSurfView()` returns an object with these methods:

| Method | What it does |
|----|----|
| `setView("medial")` | Turns both hemispheres to a standard view |
| `selectLayer("depth")` | Shows another map |
| `exportPNG()` | Returns the current picture as a PNG data URL |
| `resize()` | Fits the viewer to its element after a layout change |
| `dispose()` | Removes the viewer and frees its graphics memory |

Call `dispose()` when your page removes or replaces the viewer. Browsers
limit how many WebGL views can be open at once.
