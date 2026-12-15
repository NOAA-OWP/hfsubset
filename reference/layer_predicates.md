# Predicates that select a layer's rows

Uses a range where the layer has the matching index (`flowpaths`,
`divides`, and flowline-indexed layers); otherwise the id sets. POIs are
selected by flowpath: their copy of the index is stale in the NWM v4 and
NWE 1.0 deliveries.

## Usage

``` r
layer_predicates(layer, cols, ctx, range_ok = TRUE)
```

## Arguments

- layer:

  Layer name.

- cols:

  The layer's column names.

- ctx:

  Output of
  [`subset_by_index()`](https://lynker-spatial.github.io/hfsubset/reference/subset_by_index.md).

- range_ok:

  Use the range at all; see
  [`store_range_ok()`](https://lynker-spatial.github.io/hfsubset/reference/store_range_ok.md).

## Value

A list of predicates (OR-ed), possibly empty.
