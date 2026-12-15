# View hydrofabric layers with mapview

View hydrofabric layers with mapview

## Usage

``` r
hfview(x, quiet = FALSE, drop_empty = TRUE)
```

## Arguments

- x:

  A list of layers, as returned by
  [`hfsubset()`](https://lynker-spatial.github.io/hfsubset/reference/hfsubset.md)
  (non-`sf` elements and `NULL`s are skipped), or a path to a
  GeoPackage.

- quiet:

  Logical; if TRUE, suppress messages when mapview isn't installed or no
  layers found.

- drop_empty:

  Logical; if TRUE, drop sf layers with zero rows. Default TRUE.

## Value

A mapview object (if any layers + mapview available) or NULL
(invisibly).

## Examples

``` r
if (FALSE) { # \dontrun{
# View the layers returned by a subset
sub <- hfsubset("conus_nextgen.gpkg", gage = "09112500")
hfview(sub)

# Or view a GeoPackage directly
hfview("subset.gpkg")
} # }
```
