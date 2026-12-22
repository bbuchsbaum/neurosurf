# Saturated signed surface overlay colors

Saturated signed surface overlay colors

## Usage

``` r
surface_heat_colors(signed = TRUE)
```

## Arguments

- signed:

  Include the negative blue/cyan ramp as well as red/yellow.

## Value

Hexadecimal color anchors, ordered from low to high values.

## Examples

``` r
range(match(c("#00FFFF", "#FFFF00"), surface_heat_colors()))
#> [1]   1 256
length(surface_heat_colors(signed = FALSE))
#> [1] 128
```
