# Find what is upstream of an origin using the index

Returns `NULL` if there is no index, or if it is stale (a flowpath range
doesn't hold `num_upstreams + 1` rows). The caller then walks the
network.

## Usage

``` r
subset_by_index(store, origin, terminus = "feature", verbose = FALSE)
```

## Arguments

- store:

  A store object.

- origin:

  List of candidate `fp` (flowpath) and `fl` (flowline) ids. If there
  are several, the most downstream one is used.

- terminus:

  `"feature"`: the origin and everything upstream of it. `"outlet"`:
  everything draining to the point the origin drains to (its nexus), so
  other tributaries joining there are included.

- verbose:

  Logical.

## Value

The id sets and ranges for the subset.
