# Write a GeoPackage subset by copying rows straight from the source.
#
# Each layer is copied with INSERT ... SELECT using the WHERE clause from the
# read, so geometry, types, names and FIDs are unchanged. Then we:
#   - recompute the upstream index for the subset
#   - copy the source's spatial index rows (or build one with wk if missing)
#   - recreate the source's triggers and attribute indexes
# The file is written to a temp path and renamed when done.

# Can every layer be copied directly from the store?
.gpkg_can_copy <- function(store, layers) {
  inherits(store, "ogr_store") && length(layers) > 0L &&
    all(vapply(layers, function(l) is.list(.gpkg_layer_info(store, l)), logical(1)))
}

# Read-only SQLite URI for a path.
.sqlite_ro_uri <- function(path) {
  p <- normalizePath(path, winslash = "/", mustWork = TRUE)
  p <- gsub("%", "%25", p, fixed = TRUE)
  p <- gsub("?", "%3f", p, fixed = TRUE)
  p <- gsub("#", "%23", p, fixed = TRUE)
  paste0("file:", p, "?mode=ro")
}

.q <- function(x) paste0('"', gsub('"', '""', x, fixed = TRUE), '"')

# Copy each layer's rows into `outfile`: by `rowids` from the read when we
# have them (no second table scan), else by `wheres`. `out` is the same
# subset in memory, used to recompute the upstream index. Returns the path.
.gpkg_write_subset <- function(store, outfile, wheres, out, rowids = list(), verbose = FALSE) {
  layers <- names(wheres)
  if (!grepl("\\.gpkg$", outfile, ignore.case = TRUE)) outfile <- paste0(outfile, ".gpkg")
  outdir <- dirname(outfile)
  if (!dir.exists(outdir)) dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = outdir, fileext = ".gpkg.tmp")
  on.exit(unlink(tmp), add = TRUE)

  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  on.exit(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con), add = TRUE, after = FALSE)
  DBI::dbExecute(con, sprintf("ATTACH %s AS src", DBI::dbQuoteString(con, .sqlite_ro_uri(store$src))))
  for (p in c("application_id", "user_version")) {
    v <- DBI::dbGetQuery(con, sprintf("PRAGMA src.%s", p))[[1]]
    DBI::dbExecute(con, sprintf("PRAGMA main.%s = %d", p, as.integer(v)))
  }
  DBI::dbExecute(con, "PRAGMA journal_mode = OFF")
  DBI::dbExecute(con, "PRAGMA synchronous = OFF")

  master <- DBI::dbGetQuery(con, "SELECT type, name, tbl_name, sql FROM src.sqlite_master WHERE sql IS NOT NULL")
  tables <- master[master$type == "table", , drop = FALSE]
  meta <- tables$name[grepl("^gpkg_", tables$name) | tables$name == "layer_styles"]

  DBI::dbBegin(con)
  # GeoPackage metadata, only for the copied layers
  in_layers <- paste(DBI::dbQuoteString(con, layers), collapse = ", ")
  for (m in meta) {
    DBI::dbExecute(con, tables$sql[tables$name == m])
    cols <- DBI::dbGetQuery(con, sprintf("SELECT name FROM pragma_table_info(%s)",
      DBI::dbQuoteString(con, m)))$name
    key <- intersect(c("table_name", "f_table_name"), cols)[1]
    where <- if (is.na(key)) "1 = 1" else sprintf("%s IS NULL OR %s IN (%s)", .q(key), .q(key), in_layers)
    DBI::dbExecute(con, sprintf("INSERT INTO main.%s SELECT * FROM src.%s WHERE %s", .q(m), .q(m), where))
  }

  # layers
  for (l in layers) {
    DBI::dbExecute(con, tables$sql[tables$name == l])
    where <- wheres[[l]]
    if (!is.null(rowids[[l]])) {
      DBI::dbWriteTable(con, "temp_rows", data.frame(r = sort(as.numeric(rowids[[l]]))),
        temporary = TRUE, overwrite = TRUE)
      where <- "rowid IN (SELECT r FROM temp.temp_rows)"
    }
    DBI::dbExecute(con, sprintf("INSERT INTO main.%s SELECT * FROM src.%s WHERE %s",
      .q(l), .q(l), where))
  }
  DBI::dbExecute(con, "DROP TABLE IF EXISTS temp.temp_rows")

  .gpkg_restamp_index(con, store, out[layers])

  # spatial indexes
  for (l in layers) {
    info <- .gpkg_layer_info(store, l)
    if (is.null(info$geom) || is.na(info$fid)) next
    rt <- paste0("rtree_", l, "_", info$geom)
    src_rt <- tables$sql[tables$name == rt]
    if (length(src_rt)) {
      DBI::dbExecute(con, src_rt)
      DBI::dbExecute(con, sprintf(
        "INSERT INTO main.%1$s SELECT r.* FROM src.%1$s r WHERE r.id IN (SELECT %2$s FROM main.%3$s)",
        .q(rt), .q(info$fid), .q(l)))
    } else {
      .gpkg_build_rtree(con, l, info, rt)
    }
  }

  # triggers and attribute indexes
  copied <- c(meta, layers)
  for (i in which(master$type %in% c("index", "trigger") & master$tbl_name %in% copied)) {
    DBI::dbExecute(con, master$sql[i])
  }

  # feature counts and extents
  now <- "strftime('%Y-%m-%dT%H:%M:%fZ', 'now')"
  for (l in layers) {
    ql <- DBI::dbQuoteString(con, l)
    if ("gpkg_ogr_contents" %in% meta) {
      DBI::dbExecute(con, sprintf(
        "UPDATE gpkg_ogr_contents SET feature_count = (SELECT count(*) FROM main.%s) WHERE table_name = %s",
        .q(l), ql))
    }
    info <- .gpkg_layer_info(store, l)
    rt <- paste0("rtree_", l, "_", info$geom)
    if (!is.null(info$geom) && DBI::dbExistsTable(con, rt)) {
      DBI::dbExecute(con, sprintf(paste(
        "UPDATE gpkg_contents SET last_change = %s,",
        "min_x = (SELECT min(minx) FROM %2$s), max_x = (SELECT max(maxx) FROM %2$s),",
        "min_y = (SELECT min(miny) FROM %2$s), max_y = (SELECT max(maxy) FROM %2$s)",
        "WHERE table_name = %3$s"), now, .q(rt), ql))
    } else {
      DBI::dbExecute(con, sprintf("UPDATE gpkg_contents SET last_change = %s WHERE table_name = %s", now, ql))
    }
  }
  DBI::dbCommit(con)
  DBI::dbExecute(con, "DETACH src")
  DBI::dbExecute(con, "ANALYZE")
  DBI::dbDisconnect(con)

  if (file.exists(outfile)) unlink(outfile)
  if (!file.rename(tmp, outfile)) {
    if (!file.copy(tmp, outfile, overwrite = TRUE)) {
      cli::cli_abort("Failed to finalize write to {.path {outfile}}.")
    }
  }
  if (verbose) cli::cli_alert_success("Wrote {length(layers)} layer{?s} -> {.path {outfile}}")
  normalizePath(outfile)
}

# Recompute upstream_id / num_upstreams for the subset. Only tables that
# already have the columns are updated; none are added.
.gpkg_restamp_index <- function(con, store, out) {
  has <- vapply(names(out), function(l) {
    all(c("upstream_id", "num_upstreams") %in% store_layer_cols(store, l))
  }, logical(1))
  if (!any(has)) {
    return(invisible())
  }
  # Read the copied tables in row order, so the numbering doesn't depend on
  # the order the read happened to return rows in.
  keys <- c("flowpath_id", "flowpath_toid", "nexus_id", "nexus_toid",
    "flowline_id", "flowline_toid")
  attrs <- lapply(stats::setNames(names(out), names(out)), function(l) {
    cols <- intersect(keys, store_layer_cols(store, l))
    if (!length(cols)) return(NULL)
    DBI::dbGetQuery(con, sprintf("SELECT %s FROM main.%s ORDER BY rowid",
      paste(vapply(cols, .q, ""), collapse = ", "), .q(l)))
  })
  attrs <- Filter(Negate(is.null), attrs)
  stamped <- hfutils::hf_stamp_upstream_index(attrs)
  for (l in intersect(names(out)[has], names(stamped))) {
    x <- stamped[[l]]
    key <- intersect(c("flowline_id", "flowpath_id"), names(x))
    # use the id that maps to one index value: flowline_id or flowpath_id
    key <- Filter(function(k) {
      u <- unique(x[, c(k, "upstream_id", "num_upstreams")])
      !anyDuplicated(u[[k]])
    }, key)
    if (!length(key)) next
    key <- key[[1]]
    u <- unique(x[, c(key, "upstream_id", "num_upstreams")])
    names(u) <- c("k", "u", "n")
    DBI::dbWriteTable(con, "temp_ui", u, temporary = TRUE, overwrite = TRUE)
    DBI::dbExecute(con, "CREATE INDEX temp.temp_ui_k ON temp_ui(k)")
    DBI::dbExecute(con, sprintf(paste(
      "UPDATE main.%1$s SET",
      "upstream_id = (SELECT t.u FROM temp_ui t WHERE t.k = main.%1$s.%2$s),",
      "num_upstreams = (SELECT t.n FROM temp_ui t WHERE t.k = main.%1$s.%2$s)"),
      .q(l), .q(key)))
    DBI::dbExecute(con, "DROP TABLE temp_ui")
  }
  invisible()
}

# Build a spatial index from wk envelopes when the source has none. No
# update triggers are added; GDAL adds them if the file is edited later.
.gpkg_build_rtree <- function(con, l, info, rt) {
  g <- DBI::dbGetQuery(con, sprintf("SELECT %s AS id, %s AS w FROM main.%s",
    .q(info$fid), .gpkg_wkb_sql(info$geom), .q(l)))
  DBI::dbExecute(con, sprintf("CREATE VIRTUAL TABLE %s USING rtree(id, minx, maxx, miny, maxy)", .q(rt)))
  if (nrow(g)) {
    ok <- lengths(g$w) > 0L
    env <- unclass(wk::wk_envelope(wk::new_wk_wkb(unclass(g$w)[ok])))
    box <- data.frame(id = g$id[ok], minx = env$xmin, maxx = env$xmax, miny = env$ymin, maxy = env$ymax)
    box <- box[is.finite(box$minx), , drop = FALSE] # skip empty geometries
    if (nrow(box)) {
      DBI::dbWriteTable(con, "temp_rt", box, temporary = TRUE, overwrite = TRUE)
      DBI::dbExecute(con, sprintf("INSERT INTO main.%s SELECT * FROM temp_rt", .q(rt)))
      DBI::dbExecute(con, "DROP TABLE temp_rt")
    }
  }
  if (!DBI::dbExistsTable(con, "gpkg_extensions")) {
    DBI::dbExecute(con, paste(
      "CREATE TABLE gpkg_extensions (table_name TEXT, column_name TEXT,",
      "extension_name TEXT NOT NULL, definition TEXT NOT NULL, scope TEXT NOT NULL,",
      "CONSTRAINT ge_tce UNIQUE (table_name, column_name, extension_name))"))
  }
  DBI::dbExecute(con, paste(
    "INSERT OR IGNORE INTO gpkg_extensions VALUES (?, ?, 'gpkg_rtree_index',",
    "'http://www.geopackage.org/spec120/#extension_rtree', 'write-only')"),
    params = list(l, info$geom))
  invisible()
}
