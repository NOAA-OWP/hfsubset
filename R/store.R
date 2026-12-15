#' Create a new store structure
#' @keywords internal
new_store <- function(...) {
  structure(list(...), class = "store")
}


#' Check if a store has a layer
#' @returns `logical(n)`
#' @keywords internal
store_has_layer <- function(store, layer, ...) {
  # Preconditions
  stopifnot(all(is.character(layer)))

  .pred <- UseMethod("store_has_layer")

  # Postconditions
  stopifnot(is.logical(.pred))
  stopifnot(length(.pred) == length(layer))

  .pred
}


#' Get a store layer
#' @returns Object inheriting from `tbl`
#' @keywords internal
store_get_layer <- function(store, layer, ...) {
  # Preconditions
  stopifnot(length(layer) == 1)
  stopifnot(is.character(layer))

  .tbl <- UseMethod("store_get_layer")

  # Postconditions: must be something the dplyr verbs + collect() understand.
  # dbplyr tbls inherit "tbl"; arrow datasets/queries are ArrowObjects (NOT
  # "tbl") yet support the same lazy filter/collect contract, so accept both.
  stopifnot(inherits(.tbl, "tbl") || inherits(.tbl, "ArrowObject"))

  .tbl
}


#' Return column names for a store layer
#' @returns character vector of column names
#' @keywords internal
store_layer_cols <- function(store, layer, ...) {
  UseMethod("store_layer_cols")
}

#' @keywords internal
store_layer_cols.default <- function(store, layer, ...) {
  tbl <- store_get_layer(store, layer)
  names(dplyr::collect(utils::head(tbl, 0L)))
}


#' CRS of a store layer
#'
#' For stores that return WKB. GeoParquet reads it from the `geo` metadata;
#' the Lynker Spatial store is CONUS only (EPSG:5070).
#' @returns Something [sf::st_crs()] accepts, or `NULL`.
#' @keywords internal
store_layer_crs <- function(store, layer, ...) {
  UseMethod("store_layer_crs")
}

#' @keywords internal
store_layer_crs.default <- function(store, layer, ...) 5070L
