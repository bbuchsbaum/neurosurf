# Serialize a SurfaceScene as a surfview.scene.v1 manifest

Serialize a SurfaceScene as a surfview.scene.v1 manifest

## Usage

``` r
surface_scene_manifest(scene, asset_mode = scene@asset_mode, asset_dir = NULL)
```

## Arguments

- scene:

  A `SurfaceScene`.

- asset_mode:

  `"inline"` or `"directory"`.

- asset_dir:

  Directory for adjacent binary assets. Required for directory mode.

## Value

A JSON-compatible named list. Directory mode also writes canonical
content-addressed assets to `asset_dir`.

## Examples

``` r
scene <- surface_scene(
  example_surface_geometry(),
  layers = surface_layer("statistic", c(-2, -1, 1, 2)),
  fallback = "Statistic on a small example surface.",
  alt_text = "Example surface coloured by statistic."
)
names(surface_scene_manifest(scene))
#> [1] "schemaVersion" "id"            "assets"        "geometries"   
#> [5] "layers"        "selectedLayer"
```
