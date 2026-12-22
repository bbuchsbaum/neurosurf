# Write a deterministic surface raster to PNG

Write a deterministic surface raster to PNG

## Usage

``` r
write_surface_rgba(x, file)
```

## Arguments

- x:

  A `surface_rgba` object.

- file:

  Output PNG path.

## Value

The normalized path, invisibly.

## Examples

``` r
geom <- example_surface_geometry()
panel <- render_surface_rgba(geom, 1:4, camera = "dorsal",
                             width = 60, height = 50, antialias = 1)
file <- write_surface_rgba(panel, tempfile(fileext = ".png"))
unlink(file)
```
