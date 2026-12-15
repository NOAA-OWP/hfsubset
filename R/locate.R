#' Locate the divide containing a point
#'
#' Finds the divide that contains `xy`, for [hfsubset()]'s point origin. The
#' point is transformed to the layer's CRS, candidates come from the spatial
#' index, and containment is then tested exactly.
#'
#' @param store  A store object.
#' @param xy     Numeric length-2 vector, `c(x, y)` (e.g. `c(lon, lat)`).
#' @param crs_pt CRS of `xy`. Default EPSG:4326 (WGS84 lon/lat).
#' @param layer  Polygon layer to test containment against. Default "divides".
#' @returns An `sf` of the matching divide row(s); zero rows if the point falls
#'   outside the fabric.
#' @keywords internal
store_locate_point <- function(store, xy, crs_pt = 4326, layer = "divides", ...) {
  stopifnot(length(xy) == 2, is.numeric(xy) || is.integer(xy))
  UseMethod("store_locate_point")
}

#' @keywords internal
#
# GeoPackage: GDAL's `wkt_filter` uses the R-tree, so only polygons whose
# bounding box covers the point are read.
store_locate_point.ogr_store <- function(store, xy, crs_pt = 4326, layer = "divides", ...) {
  if (!layer %in% store$layers) {
    cli::cli_abort(c("!" = "No {.strong {layer}} layer in the source for point lookup."))
  }
  tgt_crs <- store$crs[[layer]]

  pt <- sf::st_sfc(sf::st_point(as.numeric(xy)), crs = crs_pt)
  if (!is.na(sf::st_crs(tgt_crs))) {
    pt <- sf::st_transform(pt, tgt_crs)
  }

  cand <- sf::st_read(
    store$src,
    layer = layer,
    wkt_filter = sf::st_as_text(pt),
    quiet = TRUE
  )
  if (nrow(cand) == 0) {
    return(cand)
  }
  inside <- lengths(sf::st_intersects(cand, pt)) > 0
  cand[inside, , drop = FALSE]
}

#' @keywords internal
#
# Other stores have no spatial index, so the whole divides layer is read.
store_locate_point.default <- function(store, xy, crs_pt = 4326, layer = "divides", ...) {
  if (!store_has_layer(store, layer)) {
    cli::cli_abort(c("!" = "No {.strong {layer}} layer in the source for point lookup."))
  }
  cli::cli_alert_info(
    "Point lookup on a non-OGR store reads the full {.strong {layer}} layer (no spatial index)."
  )
  div <- dplyr::collect(store_get_layer(store, layer))
  div <- .to_sf_if_geom(div, crs = 5070L)
  if (!inherits(div, "sf")) {
    cli::cli_abort(c("!" = "Could not build geometry from {.strong {layer}} for point lookup."))
  }
  pt <- sf::st_transform(
    sf::st_sfc(sf::st_point(as.numeric(xy)), crs = crs_pt),
    sf::st_crs(div)
  )
  inside <- lengths(sf::st_intersects(div, pt)) > 0
  div[inside, , drop = FALSE]
}
