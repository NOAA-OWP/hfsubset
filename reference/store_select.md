# Read the rows of a layer that match any predicate

Read the rows of a layer that match any predicate

## Usage

``` r
store_select(store, layer, preds, cols = NULL, geometry = TRUE, ...)
```

## Arguments

- store:

  A store object.

- layer:

  Layer name.

- preds:

  List of predicates (`.p_range()` / `.p_in()`), OR-ed together.

- cols:

  Optional column names to return. With `geometry = FALSE` only these
  are read.

- geometry:

  Logical. `FALSE` reads attributes only.

## Value

A data.frame (or `sf` for spatial layers when `geometry = TRUE`).
