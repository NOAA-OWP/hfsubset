# Read GeoPackage layers with SQLite and wk instead of GDAL.
#
# A GeoPackage geometry is a small "GP" header followed by WKB. We strip the
# header in SQL and decode the WKB with wk. The result matches sf::st_read()
# and is much faster. Tables that aren't plain GeoPackage layers still go
# through st_read().

# SQL that drops the 8-byte header and the envelope (size set by flag bits
# 1-3), leaving WKB.
.gpkg_wkb_sql <- function(col) {
  sprintf(paste0(
    "substr(\"%1$s\", 9 + CASE (instr('0123456789ABCDEF', ",
    "substr(hex(substr(\"%1$s\", 4, 1)), 2, 1)) - 1) / 2 ",
    "WHEN 1 THEN 32 WHEN 2 THEN 48 WHEN 3 THEN 48 WHEN 4 THEN 64 ELSE 0 END)"
  ), col)
}

# Geometry column and CRS (NULL for attribute tables), declared column types,
# and the FID column for `layer`. FALSE if it isn't a GeoPackage table.
.gpkg_layer_info <- function(store, layer) {
  if (!is.environment(store$env)) {
    return(NULL)
  }
  if (!is.null(store$env$gpkg[[layer]])) {
    return(store$env$gpkg[[layer]])
  }
  con <- .ogr_con(store)
  info <- tryCatch(
    {
      ct <- DBI::dbGetQuery(con,
        "SELECT data_type FROM gpkg_contents WHERE table_name = ?",
        params = list(layer))
      if (!nrow(ct)) stop("not a gpkg table")
      cols <- DBI::dbGetQuery(con, sprintf(
        "SELECT name, upper(type) AS type, pk FROM pragma_table_info('%s')",
        gsub("'", "''", layer)))
      gc <- DBI::dbGetQuery(con, paste(
        "SELECT g.column_name, g.srs_id, s.definition",
        "FROM gpkg_geometry_columns g",
        "LEFT JOIN gpkg_spatial_ref_sys s ON s.srs_id = g.srs_id",
        "WHERE g.table_name = ?"), params = list(layer))
      geom <- if (nrow(gc)) gc$column_name[1] else NULL
      crs <- if (is.null(geom)) {
        NULL
      } else if (!is.na(gc$definition[1]) && !gc$definition[1] %in% c("", "undefined")) {
        sf::st_crs(gc$definition[1])
      } else if (gc$srs_id[1] > 0) {
        sf::st_crs(gc$srs_id[1])
      } else {
        sf::st_crs(NA)
      }
      list(geom = geom, crs = crs,
        types = stats::setNames(cols$type, cols$name),
        fid = cols$name[cols$pk == 1 & grepl("^INT", cols$type)][1])
    },
    error = function(e) FALSE
  )
  store$env$gpkg[[layer]] <- info
  info
}

# Match GDAL's R types: INTEGER (64-bit) -> double, INT and smaller ->
# integer, BOOLEAN -> logical, DATE/DATETIME -> Date/POSIXct.
.gpkg_coerce <- function(df, types) {
  for (n in intersect(names(df), names(types))) {
    t <- types[[n]]
    x <- df[[n]]
    df[[n]] <- switch(sub("\\(.*$", "", t),
      BOOLEAN = as.logical(x),
      INTEGER = as.double(x),
      INT = , MEDIUMINT = , SMALLINT = , TINYINT = as.integer(x),
      REAL = , FLOAT = , DOUBLE = as.double(x),
      DATE = as.Date(x),
      DATETIME = as.POSIXct(x, tz = "UTC",
        tryFormats = c("%Y-%m-%dT%H:%M:%OSZ", "%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %H:%M:%OS")),
      x
    )
  }
  df
}

# Rows of `layer` matching `where`, shaped like st_read() output: no FID,
# geometry last, mixed single/multi promoted to multi. NULL if the layer
# can't be read this way.
.gpkg_read <- function(store, layer, where = "1 = 1") {
  info <- .gpkg_layer_info(store, layer)
  if (!is.list(info)) {
    return(NULL)
  }
  attrs <- setdiff(names(info$types), c(info$fid, info$geom))
  sel <- c(sprintf('"%s"', attrs), 'rowid AS "..rowid"')
  if (!is.null(info$geom)) sel <- c(sel, paste(.gpkg_wkb_sql(info$geom), "AS \"..wkb\""))
  d <- DBI::dbGetQuery(.ogr_con(store),
    sprintf('SELECT %s FROM "%s" WHERE %s', paste(sel, collapse = ", "), layer, where))
  out <- .gpkg_coerce(d[attrs], info$types)
  attr(out, "rowid") <- d[["..rowid"]] # lets the writer copy these exact rows
  if (is.null(info$geom)) {
    return(out)
  }
  g <- d[["..wkb"]]
  g <- wk::new_wk_wkb(lapply(g, function(b) if (length(b)) b else NULL))
  sfc <- wk::wk_handle(g, wk::sfc_writer())
  sfc <- .promote_to_multi(sfc)
  sf::st_crs(sfc) <- info$crs
  out[[info$geom]] <- sfc
  out <- sf::st_sf(out, sf_column_name = info$geom)
  attr(out, "rowid") <- d[["..rowid"]]
  out
}

# Same as st_read(promote_to_multi = TRUE).
.promote_to_multi <- function(sfc) {
  if (!inherits(sfc, "sfc_GEOMETRY") || !length(sfc)) {
    return(sfc)
  }
  t <- unique(as.character(sf::st_geometry_type(sfc, by_geometry = TRUE)))
  if (all(t %in% c("POLYGON", "MULTIPOLYGON"))) {
    sf::st_cast(sfc, "MULTIPOLYGON")
  } else if (all(t %in% c("LINESTRING", "MULTILINESTRING"))) {
    sf::st_cast(sfc, "MULTILINESTRING")
  } else if (all(t %in% c("POINT", "MULTIPOINT"))) {
    sf::st_cast(sfc, "MULTIPOINT")
  } else {
    sfc
  }
}
