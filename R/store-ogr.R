#' Create a lazy OGR store
#'
#' Reads layer names and CRS once, and caches column names, so a subset
#' doesn't reopen the file for each lookup. Queries share one read-only
#' SQLite connection, closed by [store_close()].
#' @param src Source URI
#' @keywords internal
ogr_store <- function(src) {
  li <- try(sf::st_layers(src), silent = TRUE)
  ok <- !inherits(li, "try-error")
  store <- new_store(
    src    = src,
    layers = if (ok) li$name else character(),
    crs    = if (ok) stats::setNames(li$crs, li$name) else NULL,
    env    = new.env(parent = emptyenv())
  )
  class(store) <- c("ogr_store", class(store))
  store
}

# The store's shared read-only SQLite connection.
.ogr_con <- function(store) {
  con <- store$env$con
  if (is.null(con) || !DBI::dbIsValid(con)) {
    require_pkg("RSQLite")
    con <- DBI::dbConnect(RSQLite::SQLite(), store$src, flags = RSQLite::SQLITE_RO)
    store$env$con <- con
  }
  con
}

#' Release a store's open resources
#' @keywords internal
store_close <- function(store) {
  con <- if (is.environment(store$env)) store$env$con else NULL
  if (!is.null(con) && DBI::dbIsValid(con)) DBI::dbDisconnect(con)
  invisible(NULL)
}

#' @keywords internal
store_has_layer.ogr_store <- function(store, layer, ...) {
  layer %in% store$layers
}


#' @keywords internal
# `as_ogr()` returns a `tbl_OGRSQLConnection` (extends dbplyr's `tbl_dbi`), so
# the later dplyr verbs + `collect()` on this object dispatch through dbplyr at
# runtime. dbplyr is therefore a required Import even though it is never called
# as `dbplyr::`; do not drop it on the "unused import" NOTE.
store_get_layer.ogr_store <- function(store, layer, ...) {
  hfutils::as_ogr(store$src, layer, ...)
}


#' @keywords internal
store_layer_cols.ogr_store <- function(store, layer, ...) {
  cached <- store$env$cols[[layer]]
  if (!is.null(cached)) {
    return(cached)
  }
  cols <- DBI::dbGetQuery(.ogr_con(store),
    sprintf("SELECT name FROM pragma_table_info('%s')", gsub("'", "''", layer)))$name
  if (!length(cols)) { # not a plain table (e.g. a non-GPKG OGR source)
    cols <- names(sf::st_read(store$src,
      query = sprintf('SELECT * FROM "%s" LIMIT 0', layer), quiet = TRUE))
  }
  store$env$cols[[layer]] <- cols
  cols
}


#' @keywords internal
store_layer_crs.ogr_store <- function(store, layer, ...) {
  if (!is.null(store$crs) && layer %in% names(store$crs)) store$crs[[layer]] else NULL
}
