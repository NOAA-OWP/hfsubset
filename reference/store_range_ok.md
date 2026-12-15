# Can a layer be selected by an `upstream_id` range without a full scan?

In a GeoPackage, only if `upstream_id` is indexed. A range OR-ed with an
id list on an unindexed column makes SQLite read the whole table,
geometry included; the delivered fabrics index it on `flowpaths` only.
Other stores always say yes (Parquet prunes row groups by range).

## Usage

``` r
store_range_ok(store, layer)
```

## Arguments

- store:

  A store object.

- layer:

  Layer name.

## Value

Logical.
