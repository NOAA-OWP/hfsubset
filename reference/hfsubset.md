# Subset a hydrofabric upstream of an origin

Selects everything upstream of an origin (a `flowpath_id`, reference id,
`hl_reference`, gage or point) from a GeoPackage or GeoParquet
hydrofabric, and returns or writes those layers.

## Usage

``` r
hfsubset(
  src,
  id,
  comid,
  hl_reference,
  gage,
  xy,
  outfile = NULL,
  lyrs = c("flowpaths", "flowlines", "divides", "nexus", "network", "hydrolocations",
    "pois", "lakes", "flowpath-attributes", "flowline-attributes", "divide-attributes"),
  crs = NULL,
  verbose = FALSE,
  check = FALSE,
  cache = TRUE,
  optimize = TRUE,
  index = TRUE,
  terminus = c("feature", "outlet")
)
```

## Arguments

- src:

  A GeoPackage (`.gpkg`), the root directory of a GeoParquet fabric with
  one hive-partitioned directory per layer
  (`<root>/<layer>/vpuid=01/part-0.parquet`), or an `ls://` URI.

- id:

  Origin `flowpath_id` (character).

- comid:

  Origin reference id (NHDPlusV2 COMID where available).

- hl_reference:

  Origin `hl_reference` (e.g. `nwis-09112500`), matched whole:
  `nwis-0123456` does not match `nwis-01234567`.

- gage:

  Origin USGS gage id (e.g. `"09112500"`). Convenience for
  `hl_reference = paste0("nwis-", gage)`.

- xy:

  Origin point as `c(x, y)` (defaults to lon/lat, EPSG:4326). Resolved
  to the containing divide, then to its flowpath. Uses the GPKG R-tree
  on OGR stores; reads the full divides layer otherwise.

- outfile:

  Optional path to write the subset to a new GeoPackage.

- lyrs:

  Character vector of layer names to extract. Layers the fabric lacks
  are skipped. Defaults to every layer of a NextGen fabric.

- crs:

  CRS for GeoParquet layers. Default: read from the file.

- verbose:

  Logical. Emit progress messages. Default `FALSE`.

- check:

  Logical. Run `hfutils::hf_check_invariants("ngen", ...)` on the
  subset; problems are warnings. Default `FALSE`.

- cache:

  Logical. When walking a non-GeoPackage store, keep each VPU's network
  graph in memory for later calls. Default `TRUE`. See
  [`hfsubset_clear_cache()`](https://lynker-spatial.github.io/hfsubset/reference/hfsubset_clear_cache.md).

- optimize:

  Logical. When writing `outfile`, index and optimize the GeoPackage via
  [`optimize_gpkg()`](https://lynker-spatial.github.io/hfsubset/reference/optimize_gpkg.md).
  Default `TRUE`.

- index:

  Logical. Use the upstream index (`upstream_id`, `num_upstreams`) if
  the fabric has one. If it is missing or stale, walk the network
  instead. Default `TRUE`. See
  `vignette("upstream-index", package = "hydrofabric")`.

- terminus:

  Where the subset ends. `"feature"` (default): the requested flowpath
  and everything upstream of it. `"outlet"`: everything draining to the
  point that flowpath drains to (its nexus, usually where a gage or POI
  sits), so other tributaries joining there are included.

## Value

A named list of layers (`sf` for spatial ones). With `outfile`, the same
list, invisibly.

## Details

Fabrics with an upstream index (NWM v4 / OWP and NWE) are subset with
range queries. Fabrics without one are subset by walking the network.

## Examples

``` r
if (FALSE) { # \dontrun{
# Subset upstream of a USGS gage from a local GeoPackage, returning layers
sub <- hfsubset("conus_nextgen.gpkg", gage = "09112500")

# Subset by origin reference id and write an optimized GeoPackage
hfsubset(
  "conus_nextgen.gpkg",
  comid = 101,
  outfile = "subset.gpkg"
)

# Subset by point (lon/lat) from a hive-partitioned GeoParquet store
hfsubset("path/to/parquet_store", xy = c(-105.1, 40.1), crs = 5070)
} # }
```
