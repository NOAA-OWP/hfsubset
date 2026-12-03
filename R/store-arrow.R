#' @keywords internal
arrow_store <- function(src) {
  require_pkg("arrow")
  store <- new_store(src = src)
  class(store) <- c("arrow_store", class(store))
  store
}


#' @keywords internal
store_has_layer.arrow_store <- function(store, layer, ...) {
  require_pkg("arrow")

  p <- file.path(store$src, layer)
  ok <- try(
    {
      ds <- arrow::open_dataset(p, ...)
      invisible(ds$schema$names)
      TRUE
    },
    silent = TRUE)
  isTRUE(ok)
}


#' @keywords internal
store_get_layer.arrow_store <- function(store, layer, ...) {
  require_pkg("arrow")
  arrow::open_dataset(file.path(store$src, layer), ...)
}


#' @keywords internal
#
# GeoParquet stores the CRS in the `geo` metadata. No `crs` key means
# OGC:CRS84. With no metadata at all we assume EPSG:5070 and warn.
store_layer_crs.arrow_store <- function(store, layer, ...) {
  geo <- tryCatch(store_get_layer(store, layer)$metadata$geo, error = function(e) NULL)
  if (!is.null(geo) && requireNamespace("jsonlite", quietly = TRUE)) {
    g <- tryCatch(jsonlite::fromJSON(geo, simplifyVector = FALSE), error = function(e) NULL)
    col <- if (!is.null(g)) g$columns[[g$primary_column %||% "geometry"]] else NULL
    if (!is.null(col)) {
      if (is.null(col$crs)) {
        return("OGC:CRS84")
      }
      # PROJJSON per spec; older hfutils files store WKT
      crs <- tryCatch(
        if (is.character(col$crs)) {
          sf::st_crs(col$crs)
        } else {
          sf::st_crs(as.character(jsonlite::toJSON(col$crs, auto_unbox = TRUE, digits = NA)))
        },
        error = function(e) NULL
      )
      if (!is.null(crs) && !is.na(crs)) {
        return(crs)
      }
    }
  }
  cli::cli_alert_warning(
    "No CRS in the GeoParquet metadata of {.strong {layer}}; assuming EPSG:5070. Pass {.arg crs} to override."
  )
  5070L
}
