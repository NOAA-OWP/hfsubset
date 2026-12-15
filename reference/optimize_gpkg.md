# Index and optimize a hydrofabric GeoPackage

Makes a GeoPackage quick to query and to subset again:

## Usage

``` r
optimize_gpkg(gpkg, extra_cols = character(), verbose = FALSE)
```

## Arguments

- gpkg:

  Path to a GeoPackage written by
  [`hfsubset()`](https://lynker-spatial.github.io/hfsubset/reference/hfsubset.md).

- extra_cols:

  Additional column names to index when present.

- verbose:

  Logical; report indices created and R-trees rebuilt.

## Value

The `gpkg` path, invisibly.

## Details

1.  indexes the id columns of every table (`flowpath_id`, `divide_id`,
    `vpuid` and so on), so selecting by id doesn't scan the table;

2.  rebuilds any feature layer's missing spatial index;

3.  runs `ANALYZE` and `PRAGMA optimize` so SQLite's planner uses them.

## Examples

``` r
if (FALSE) { # \dontrun{
# Index and optimize a written subset for fast re-querying
optimize_gpkg("subset.gpkg", verbose = TRUE)
} # }
```
