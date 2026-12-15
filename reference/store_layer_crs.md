# CRS of a store layer

For stores that return WKB. GeoParquet reads it from the `geo` metadata;
the Lynker Spatial store is CONUS only (EPSG:5070).

## Usage

``` r
store_layer_crs(store, layer, ...)
```

## Value

Something
[`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
accepts, or `NULL`.
