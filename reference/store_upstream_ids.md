# Walk the network upstream of an origin flowpath

Returns the rows of the walked layer that drain to `origin_fp_id`, with
whichever of `flowpath_id`, `flowpath_toid`, `poi_id`, `divide_id` and
`flowline_id` it has. Those ids select the rows of every other layer.

## Usage

``` r
store_upstream_ids(
  store,
  origin_fp_id,
  vpu,
  has_vpuid,
  cache = TRUE,
  layer = "network",
  ...
)
```

## Arguments

- store:

  A store object.

- origin_fp_id:

  Origin `flowpath_id`.

- vpu:

  Origin VPU id (character) or `NA`.

- has_vpuid:

  Logical; whether the network carries a `vpuid` column.

- cache:

  Logical; reuse the per-(source, VPU) graph (default path).

- layer:

  Layer to walk: `"network"`, or `"flowpaths"` for a reference fabric,
  whose `flowpath_toid` names a flowpath.

## Value

A data.frame of upstream id columns.

## Details

GeoPackages are walked in SQLite with a recursive query, which reads
only the upstream rows. Other stores read the VPU's edges once and walk
an igraph, cached per source and VPU.
