# Locate the divide containing a point

Finds the divide that contains `xy`, for
[`hfsubset()`](https://lynker-spatial.github.io/hfsubset/reference/hfsubset.md)'s
point origin. The point is transformed to the layer's CRS, candidates
come from the spatial index, and containment is then tested exactly.

## Usage

``` r
store_locate_point(store, xy, crs_pt = 4326, layer = "divides", ...)
```

## Arguments

- store:

  A store object.

- xy:

  Numeric length-2 vector, `c(x, y)` (e.g. `c(lon, lat)`).

- crs_pt:

  CRS of `xy`. Default EPSG:4326 (WGS84 lon/lat).

- layer:

  Polygon layer to test containment against. Default "divides".

## Value

An `sf` of the matching divide row(s); zero rows if the point falls
outside the fabric.
