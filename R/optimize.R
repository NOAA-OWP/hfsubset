#' Index and optimize a hydrofabric GeoPackage
#'
#' Makes a GeoPackage quick to query and to subset again:
#'
#' \enumerate{
#'   \item indexes the id columns of every table (`flowpath_id`, `divide_id`,
#'     `vpuid` and so on), so selecting by id doesn't scan the table;
#'   \item rebuilds any feature layer's missing spatial index;
#'   \item runs `ANALYZE` and `PRAGMA optimize` so SQLite's planner uses them.
#' }
#'
#' @param gpkg     Path to a GeoPackage written by [hfsubset()].
#' @param extra_cols Additional column names to index when present.
#' @param verbose  Logical; report indices created and R-trees rebuilt.
#' @returns The `gpkg` path, invisibly.
#' @examples
#' \dontrun{
#' # Index and optimize a written subset for fast re-querying
#' optimize_gpkg("subset.gpkg", verbose = TRUE)
#' }
#' @importFrom DBI dbConnect dbDisconnect dbListTables dbListFields dbExecute dbGetQuery
#' @export
optimize_gpkg <- function(gpkg, extra_cols = character(), verbose = FALSE) {
  require_pkg("RSQLite")
  stopifnot(file.exists(gpkg))

  index_cols <- unique(c(
    "flowpath_id", "flowpath_toid", "flowline_id", "flowline_toid",
    "divide_id", "nexus_id", "poi_id", "mainstem_id", "vpuid",
    "hl_reference", "hf_id", "reference_id", "id", "toid", "fid",
    extra_cols
  ))

  # ---- pass 1: discover feature layers and any missing R-trees -------------
  con <- DBI::dbConnect(RSQLite::SQLite(), gpkg)
  tables <- DBI::dbListTables(con)
  feats <- tryCatch(
    DBI::dbGetQuery(
      con,
      "SELECT c.table_name AS tbl, g.column_name AS geom
         FROM gpkg_contents c
         JOIN gpkg_geometry_columns g ON c.table_name = g.table_name
        WHERE c.data_type = 'features'"
    ),
    error = function(e) data.frame(tbl = character(), geom = character())
  )
  DBI::dbDisconnect(con)

  missing_rtree <- feats[
    !paste0("rtree_", feats$tbl, "_", feats$geom) %in% tables, ,
    drop = FALSE
  ]

  # ---- rebuild missing R-trees by rewriting the layer with GDAL -----------
  for (i in seq_len(nrow(missing_rtree))) {
    lyr <- missing_rtree$tbl[i]
    obj <- sf::st_read(gpkg, layer = lyr, quiet = TRUE)
    sf::write_sf(
      obj, dsn = gpkg, layer = lyr,
      delete_layer = TRUE,
      layer_options = "SPATIAL_INDEX=YES"
    )
    if (verbose) cli::cli_alert_info("Rebuilt spatial index for {.strong {lyr}}.")
  }

  # ---- pass 2: attribute indices + planner stats ---------------------------
  con <- DBI::dbConnect(RSQLite::SQLite(), gpkg)
  on.exit(try(DBI::dbDisconnect(con), silent = TRUE), add = TRUE)

  n_idx <- 0L
  for (tb in tables) {
    if (grepl("^(gpkg_|rtree_|sqlite_)", tb)) next
    cols <- tryCatch(DBI::dbListFields(con, tb), error = function(e) character())
    for (cc in intersect(index_cols, cols)) {
      idx <- sprintf("idx_%s_%s", gsub("[^A-Za-z0-9_]", "_", tb), cc)
      DBI::dbExecute(
        con,
        sprintf('CREATE INDEX IF NOT EXISTS "%s" ON "%s"("%s")', idx, tb, cc)
      )
      n_idx <- n_idx + 1L
    }
  }

  DBI::dbExecute(con, "ANALYZE")
  DBI::dbExecute(con, "PRAGMA optimize")

  if (verbose) {
    cli::cli_alert_success("Optimized {.path {gpkg}}: {n_idx} attribute index(es), planner stats refreshed.")
  }
  invisible(gpkg)
}
