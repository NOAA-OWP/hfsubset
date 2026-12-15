# Flowpaths that drain to the same point as `fp`

Every flowpath whose `flowpath_toid` equals `fp`'s, including `fp`. Used
for `terminus = "outlet"`. A flowpath with no downstream returns itself.

## Usage

``` r
outlet_roots(store, fp)
```

## Arguments

- store:

  A store object.

- fp:

  A flowpath id.

## Value

Character vector of flowpath ids.
