# Flowpaths with an exact `hl_reference` match

`hl_reference` can hold several references, split by `|`
(hydrolocations) or `,` (network). Each is matched whole, so
`nwis-0123456` does not match `nwis-01234567`. Hydrolocations are
checked first.

## Usage

``` r
resolve_hl_reference(store, ref)
```

## Arguments

- store:

  A store object.

- ref:

  The reference, e.g. `"nwis-09112500"`.

## Value

Character vector of flowpath ids (possibly empty).
