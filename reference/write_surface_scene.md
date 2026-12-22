# Write a standalone portable surface report

Write a standalone portable surface report

## Usage

``` r
write_surface_scene(scene, path, self_contained = FALSE, title = scene@id)
```

## Arguments

- scene:

  A `SurfaceScene`.

- path:

  Output directory.

- self_contained:

  If `TRUE`, inline both assets and the browser runtime. Otherwise,
  write the runtime and SHA-addressed assets beside `index.html`.

- title:

  HTML document title.

## Value

The path to `index.html`, invisibly.

## Details

With `self_contained = FALSE`, the function writes `index.html`, the
local surfview runtime, and content-addressed binary assets. With
`self_contained = TRUE`, it inlines the runtime and assets into one HTML
file. Neither mode requires a runtime network connection.

## See also

[`surface_scene`](https://bbuchsbaum.github.io/neurosurf/reference/surface_scene.md),
[`surfwidget`](https://bbuchsbaum.github.io/neurosurf/reference/surfwidget-methods.md)

## Examples

``` r
scene <- surface_scene(
  example_surface_geometry(),
  layers = surface_layer("statistic", c(-2, -1, 1, 2), limits = c(-2, 2)),
  id = "example",
  fallback = "Statistic on a small example surface.",
  alt_text = "Example surface coloured by statistic."
)
folder <- tempfile("report")
page <- write_surface_scene(scene, folder)
list.files(folder)
#> [1] "index.html"                                                                          
#> [2] "sha256-b5937925684b86e18b1fd893484c3ac72d09f271bf9191658c715ba8c5e0836f.values.bin"  
#> [3] "sha256-c41861748509cec7903cf9025b773179349bc8ca13aebccaba898d76c46b12af.vertices.bin"
#> [4] "sha256-d208dd4e199c9a16be7742848a5c7f59c53841fc75efe420d77ec251603b26ae.faces.bin"   
#> [5] "surfview.embed.iife.js"                                                              
unlink(folder, recursive = TRUE)
```
