#' Resolve the upstream id table for an origin flowpath
#'
#' Return the subset of the network's id table (one row per upstream
#' flowline/flowpath) that drains to `origin_fp_id`. The result carries
#' whichever of `flowpath_id`, `flowpath_toid`, `poi_id`, `divide_id`,
#' `flowline_id` the schema provides -- enough to filter every downstream layer.
#'
#' Dispatch picks the cheapest correct traversal for the backend:
#'   * `ogr_store` pushes the walk into SQLite with a recursive CTE, touching
#'     only upstream rows (no whole-VPU materialization, no graph build).
#'   * the default collects the VPU's edges once and walks an in-memory igraph,
#'     caching both per (source, VPU) for batch reuse.
#'
#' @param store        A store object.
#' @param origin_fp_id Origin `flowpath_id`.
#' @param vpu          Origin VPU id (character) or `NA`.
#' @param has_vpuid    Logical; whether the network carries a `vpuid` column.
#' @param cache        Logical; reuse the per-(source, VPU) graph (default path).
#' @param layer        Layer to walk: `"network"`, or `"flowpaths"` for a
#'   reference fabric, whose `flowpath_toid` names a flowpath.
#' @returns A data.frame of upstream id columns.
#' @keywords internal
store_upstream_ids <- function(store, origin_fp_id, vpu, has_vpuid, cache = TRUE,
                               layer = "network", ...) {
  UseMethod("store_upstream_ids")
}


# Upstream subcomponent of a directed graph (edges point downstream, so walk
# "in"). Shared by the default method.
.get_upstream <- function(graph, node_id) {
  v <- as.character(node_id)
  if (!v %in% igraph::V(graph)$name) {
    cli::cli_abort(c("!" = "Origin node {.code {v}} not present in the VPU graph."))
  }
  igraph::as_ids(igraph::subcomponent(graph, v, mode = "in"))
}


#' @keywords internal
#
# A recursive CTE walks toid -> id upstream from the origin (flowlines, or
# flowpaths for the reference fabric), so cost follows the result size, not
# the VPU. The source is opened read-only. If it has no index on the toid
# column, the (id, toid) pairs are copied to an indexed temp table first.
store_upstream_ids.ogr_store <- function(store, origin_fp_id, vpu, has_vpuid, cache = TRUE,
                                         layer = "network", ...) {
  require_pkg("RSQLite")
  cols <- store_layer_cols(store, layer)
  has_flowline <- all(c("flowline_id", "flowline_toid") %in% cols)
  con <- .ogr_con(store)

  sel <- intersect(
    c("flowpath_id", "flowpath_toid", "poi_id", "divide_id", "flowline_id"),
    cols
  )
  sel_sql <- paste(sprintf('"%s"', sel), collapse = ", ")
  seed_filter <- if (has_vpuid && !is.na(vpu)) "AND vpuid = :vpu" else ""
  id <- if (has_flowline) "flowline_id" else "flowpath_id"
  toid <- if (has_flowline) "flowline_toid" else "flowpath_toid"
  edges <- .toid_edges(con, id, toid, layer)

  sql <- sprintf('
    WITH RECURSIVE up(fid) AS (
      SELECT "%1$s" FROM "%5$s" WHERE "flowpath_id" = :origin %2$s
      UNION
      SELECT e.id FROM %3$s e JOIN up ON e.toid = up.fid
    )
    SELECT DISTINCT %4$s FROM "%5$s" WHERE "%1$s" IN (SELECT fid FROM up)',
    id, seed_filter, edges, sel_sql, layer)

  params <- list(origin = origin_fp_id)
  if (has_vpuid && !is.na(vpu)) params$vpu <- as.character(vpu)
  DBI::dbGetQuery(con, sql, params = params)
}

# Table to walk for `id` -> `toid` on `layer`: the layer itself when its toid
# column is indexed, else an indexed temp copy (built once per connection).
.toid_edges <- function(con, id, toid, layer = "network") {
  idx <- DBI::dbGetQuery(con, sprintf(paste(
    "SELECT ii.name FROM pragma_index_list('%s') il,",
    "pragma_index_info(il.name) ii WHERE ii.seqno = 0"), layer))$name
  if (toid %in% idx) {
    return(sprintf('(SELECT "%s" AS id, "%s" AS toid FROM "%s")', id, toid, layer))
  }
  nm <- gsub("[^A-Za-z0-9_]", "_", paste0("hfs_edges_", layer, "_", id))
  have <- DBI::dbGetQuery(con, "SELECT name FROM temp.sqlite_master WHERE type = 'table'")$name
  if (!nm %in% have) {
    DBI::dbExecute(con, sprintf(
      'CREATE TABLE temp.%s AS SELECT DISTINCT "%s" AS id, "%s" AS toid FROM "%s" WHERE "%s" IS NOT NULL',
      nm, id, toid, layer, toid))
    DBI::dbExecute(con, sprintf("CREATE INDEX temp.%1$s_toid ON %1$s(toid)", nm))
  }
  paste0("temp.", nm)
}


#' @keywords internal
#
# Arrow / Lynker-Spatial and any other backend: collect the VPU's edge table
# once and traverse an igraph in memory. Both the collected table and the built
# graph are identical for every origin in a VPU, so cache them per (source, VPU)
# -- the win for batch subsetting one fabric (see hfsubset_clear_cache()).
store_upstream_ids.default <- function(store, origin_fp_id, vpu, has_vpuid, cache = TRUE,
                                       layer = "network", ...) {
  key   <- paste0(.graph_cache_key(store, vpu), "::", layer)
  entry <- if (isTRUE(cache)) .graph_cache[[key]] else NULL

  if (is.null(entry)) {
    q <- store_get_layer(store, layer)
    if (has_vpuid && !is.na(vpu)) {
      q <- dplyr::filter(q, vpuid == !!vpu)
    }
    vpu_ids <- q |>
      dplyr::select(dplyr::any_of(c(
        "flowpath_id", "flowpath_toid", "flowline_id", "flowline_toid",
        "poi_id", "divide_id", "mainstem_id", "is_mainstem"
      ))) |>
      dplyr::collect()

    has_flowline <- all(c("flowline_id", "flowline_toid") %in% names(vpu_ids))

    edges <- if (has_flowline) {
      dplyr::filter(vpu_ids, !is.na(flowline_toid), !is.na(flowpath_id)) |>
        dplyr::select(flowline_id, flowline_toid) |>
        dplyr::distinct()
    } else {
      dplyr::filter(vpu_ids, !is.na(flowpath_toid), !is.na(flowpath_id)) |>
        dplyr::select(flowpath_id, flowpath_toid) |>
        dplyr::distinct()
    }
    graph <- igraph::graph_from_data_frame(edges, directed = TRUE)

    entry <- list(vpu_ids = vpu_ids, graph = graph, has_flowline = has_flowline)
    if (isTRUE(cache)) .graph_cache[[key]] <- entry
  }

  vpu_ids      <- entry$vpu_ids
  graph        <- entry$graph
  has_flowline <- entry$has_flowline

  if (has_flowline) {
    # Outlet flowline of the origin flowpath: the one whose toid leaves the fp.
    origin_fp_rows <- unique(vpu_ids[vpu_ids$flowpath_id == origin_fp_id,
      c("flowline_id", "flowline_toid")])
    if (nrow(origin_fp_rows) == 0) {
      cli::cli_abort(c("!" = "Origin flowpath {.code {origin_fp_id}} has no flowlines in the network."))
    }
    fp_fl_ids   <- origin_fp_rows$flowline_id
    outlet_mask <- !(origin_fp_rows$flowline_toid %in% fp_fl_ids)
    origin_fl   <- if (any(outlet_mask, na.rm = TRUE)) {
      origin_fp_rows$flowline_id[which(outlet_mask)[1]]
    } else {
      fp_fl_ids[[length(fp_fl_ids)]]
    }
    # Compare as character: igraph vertex names are character, so coercing the
    # id column to character is type-safe regardless of its storage type.
    fl_ids <- .get_upstream(graph, node_id = origin_fl)
    dplyr::filter(vpu_ids, as.character(flowline_id) %in% fl_ids) |>
      dplyr::distinct()
  } else {
    fp_ids <- .get_upstream(graph, node_id = origin_fp_id)
    dplyr::filter(vpu_ids, as.character(flowpath_id) %in% fp_ids) |>
      dplyr::distinct()
  }
}
