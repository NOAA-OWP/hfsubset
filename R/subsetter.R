.infer_store <- function(src) {
  # Lynker Spatial Store
  if (startsWith(src, "ls://")) {
    groups <- regmatches(src, regexec("ls://(\\d\\.\\d)/(.*)/(.*)", src))[[1]]
    return(
      lynker_spatial_store(
        version = groups[2],
        domain = groups[3],
        kind = groups[4]
      )
    )
  }

  # S3 File
  if (
    endsWith(src, ".parquet") || startsWith(src, "s3://") || dir.exists(src)
  ) {
    return(arrow_store(src))
  }

  # Local File
  if (endsWith(src, ".gpkg")) {
    return(ogr_store(src))
  }

  cli::cli_abort(c(
    "!" = "Could not infer store type from: {src}",
    "i" = "Pass store='gpkg' or store='geoparquet'."
  ))
}

st_exists <- function(src, layer, store = c("gpkg", "geoparquet")) {
  store <- match.arg(store)
  if (store == "gpkg") {
    layers <- try(sf::st_layers(src)$name, silent = TRUE)
    if (inherits(layers, "try-error")) {
      return(FALSE)
    }
    return(layer %in% layers)
  } else {
    # geoparquet: try opening dataset metadata under <src>/<layer>
    if (startsWith(src, "https://")) {
      p <- paste0(
        src,
        ifelse(!endsWith(src, "/"), "/", ""),
        layer
      )
    } else {
      p <- file.path(src, layer)
    }

    ok <- try(
      {
        ds <- arrow::open_dataset(p)
        invisible(ds$schema$names) # touch metadata
        TRUE
      },
      silent = TRUE
    )
    isTRUE(ok)
  }
}

# Back-compat with your original name/signature (gpkg only)
st_exists_legacy <- function(gpkg, layer) st_exists(gpkg, layer, "gpkg")

# Return a dplyr tbl for the requested layer
.as_tbl <- function(src, layer, store = c("gpkg", "geoparquet")) {
  store <- match.arg(store)
  if (store == "gpkg") {
    hfutils::as_ogr(src, layer) # your existing lazy OGR reader
  } else {
    arrow::open_dataset(file.path(src, layer))
  }
}

# Convert to sf if there is a recognizable geometry column (WKB preferred, fall back to WKT)
.to_sf_if_geom <- function(df, crs = NULL) {
  if (inherits(df, "sf")) {
    return(df)
  }
  nm <- names(df)
  if (!any(nm %in% c("geometry", "wkb_geometry", "geom", "wkt"))) {
    return(df)
  }
  if ("geometry" %in% nm) {
    out <- try(sf::st_as_sf(df, wkb = "geometry", crs = crs), silent = TRUE)
    if (!inherits(out, "try-error")) {
      return(out)
    }
    out <- try(sf::st_as_sf(df, wkt = "geometry", crs = crs), silent = TRUE)
    if (!inherits(out, "try-error")) return(out)
  }
  if ("wkb_geometry" %in% nm) {
    return(sf::st_as_sf(df, wkb = "wkb_geometry", crs = crs))
  }
  if ("geom" %in% nm) {
    return(sf::st_as_sf(df, wkb = "geom", crs = crs))
  }
  if ("wkt" %in% nm) {
    return(sf::st_as_sf(df, wkt = "wkt", crs = crs))
  }
  df
}

# Avoid RHS {} in base pipes: string-safe column filter
.filter_by <- function(tbl, col, vals) {
  dplyr::filter(tbl, .data[[col]] %in% vals)
}

# ---- main ------------------------------------------------------------------

#' Subset a NextGen hydrofabric from either a GPKG or layered hive-partitioned GeoParquets
#'
#' Given a hydrofabric store and an origin identifier (by `flowpath_id`,
#' by a reference id (`comid`), by an `hl_reference` tag, a gage, or a point),
#' select everything upstream of it and return/write the filtered layers.
#'
#' Fabrics with an upstream index (NWM v4 / OWP and NWE) are subset with
#' range queries. Fabrics without one are subset by walking the network.
#'
#' @param src       Path to a GeoPackage (.gpkg) OR the root directory of layered
#'                  hive-partitioned GeoParquet (e.g., <root>/<layer>/v1/vpu=01/part-*.parquet).
#'                  The store type (GeoPackage vs GeoParquet) is inferred from `src`.
#' @param id        Origin `flowpath_id` (character).
#' @param comid     Origin reference id (NHDPlusV2 COMID where available).
#' @param hl_reference Origin `hl_reference` (e.g. `nwis-09112500`), matched
#'   whole: `nwis-0123456` does not match `nwis-01234567`.
#' @param gage      Origin USGS gage id (e.g. `"09112500"`). Convenience for
#'   `hl_reference = paste0("nwis-", gage)`.
#' @param xy        Origin point as `c(x, y)` (defaults to lon/lat, EPSG:4326).
#'   Resolved to the containing divide, then to its flowpath. Uses the GPKG
#'   R-tree on OGR stores; reads the full divides layer otherwise.
#' @param outfile   Optional path to write the subset to a new GeoPackage.
#' @param lyrs      Character vector of layer names to extract. Layers the
#'   fabric lacks are skipped. Defaults to every layer of a NextGen fabric.
#' @param crs       CRS for GeoParquet layers. Default: read from the file.
#' @param verbose   Logical. Emit progress messages. Default `FALSE`.
#' @param check     Logical. If `TRUE`, run `hfutils::hf_check_invariants("ngen", ...)` on the
#'   returned subset (warnings only, does not stop). Default `FALSE`.
#' @param cache     Logical. Reuse an in-memory per-VPU network graph across
#'   calls (big win for batch subsetting). Default `TRUE`. See
#'   [hfsubset_clear_cache()].
#' @param optimize  Logical. When writing `outfile`, index and optimize the
#'   GeoPackage via [optimize_gpkg()]. Default `TRUE`.
#' @param terminus  Where the subset ends. `"feature"` (default): the
#'   requested flowpath and everything upstream of it. `"outlet"`: everything
#'   draining to the point that flowpath drains to (its nexus, usually where a
#'   gage or POI sits), so other tributaries joining there are included.
#' @param index     Logical. Use the upstream index (`upstream_id`,
#'   `num_upstreams`) if the fabric has one. If it is missing or stale, walk
#'   the network instead. Default `TRUE`. See
#'   `vignette("upstream-index", package = "hydrofabric")`.
#'
#' @return A named list of tibbles/sf if `outfile` is missing; invisibly the list after writing otherwise.
#' @examples
#' \dontrun{
#' # Subset upstream of a USGS gage from a local GeoPackage, returning layers
#' sub <- hfsubset("conus_nextgen.gpkg", gage = "09112500")
#'
#' # Subset by origin reference id and write an optimized GeoPackage
#' hfsubset(
#'   "conus_nextgen.gpkg",
#'   comid = 101,
#'   outfile = "subset.gpkg"
#' )
#'
#' # Subset by point (lon/lat) from a hive-partitioned GeoParquet store
#' hfsubset("path/to/parquet_store", xy = c(-105.1, 40.1), crs = 5070)
#' }
#' @importFrom igraph V graph_from_data_frame subcomponent as_ids
#' @importFrom dplyr filter select distinct collect any_of
#' @importFrom cli cli_abort cli_alert_info cli_alert_success cli_alert_warning
#' @importFrom rlang %||%
#' @importFrom hfutils as_ogr st_as_sf write_hydrofabric hf_check_invariants
#' @importFrom sf write_sf st_layers
#' @export
hfsubset <- function(
    src,
    id,
    comid,
    hl_reference,
    gage,
    xy,
    outfile = NULL,
    lyrs = c(
      "flowpaths",
      "flowlines",
      "divides",
      "nexus",
      "network",
      "hydrolocations",
      "pois",
      "lakes",
      "flowpath-attributes",
      "flowline-attributes",
      "divide-attributes"
    ),
    crs = NULL,
    verbose = FALSE,
    check = FALSE,
    cache = TRUE,
    optimize = TRUE,
    index = TRUE,
    terminus = c("feature", "outlet")
    ) {
  terminus <- match.arg(terminus)
  # Infer store if not provided
  store <- .infer_store(src)
  on.exit(store_close(store), add = TRUE)
  cli::cli_alert_info("Inferred store type: {class(store)[1]}")

  supplied <- c(!missing(id), !missing(comid), !missing(hl_reference),
    !missing(gage), !missing(xy))

  if (sum(supplied) != 1) {
    cli::cli_abort(c(
      "!" = "Provide exactly one of {.code id}, {.code comid}, {.code hl_reference}, {.code gage}, or {.code xy}."
    ))
  }

  # The layer to resolve origins on and walk: `network` on NextGen fabrics.
  # A reference fabric has no network layer; its flowpaths link flowpath to
  # flowpath directly (`flowpath_toid` is a flowpath id), so walk those.
  walk_layer <- if (store_has_layer(store, "network")) {
    "network"
  } else if (store_has_layer(store, "flowpaths") &&
    all(c("flowpath_id", "flowpath_toid") %in% store_layer_cols(store, "flowpaths"))) {
    "flowpaths"
  }
  net_cols <- if (!is.null(walk_layer)) store_layer_cols(store, walk_layer) else character()

  # ---- resolve origin: candidate flowpath (and flowline) ids ----------------
  # A reference id or gage can map to several flowpaths. The index path uses
  # the most downstream; the walk uses the first.
  origin <- list(fp = character(), fl = NULL)
  .from_network <- function(preds) {
    if (is.null(walk_layer)) {
      return(NULL)
    }
    store_select(store, walk_layer, preds,
      cols = c("flowpath_id", "flowline_id", "vpuid"), geometry = FALSE
    )
  }

  if (!missing(id)) {
    origin$fp <- as.character(id)
    rows <- .from_network(list(.p_in("flowpath_id", as.character(id))))
  } else if (!missing(comid)) {
    # `reference_id` on current fabrics, `hf_id` on older ones. One reference
    # reach can map to several flowlines.
    comid_col <- intersect(c("reference_id", "hf_id"), net_cols)[1]
    if (is.na(comid_col)) {
      cli::cli_abort(c("!" = "The {.strong network} layer has no {.code reference_id} or {.code hf_id} column."))
    }
    rows <- .from_network(list(.p_in(comid_col, as.character(comid))))
    origin$fp <- unique(stats::na.omit(as.character(rows$flowpath_id)))
  } else if (!missing(gage) || !missing(hl_reference)) {
    if (!missing(gage)) {
      gg <- gsub("\\s", "", as.character(gage))
      if (!grepl("^[0-9]{8,15}$", gg)) {
        cli::cli_alert_warning("Gage {.val {gg}} is not a USGS site number; resolving as {.val nwis-{gg}}.")
      }
      hl_reference <- paste0("nwis-", gg)
    }
    origin$fp <- resolve_hl_reference(store, hl_reference)
    rows <- .from_network(list(.p_in("flowpath_id", origin$fp)))
  } else {
    div <- store_locate_point(store, xy, crs_pt = if (is.null(crs)) 4326L else crs)
    if (!"divide_id" %in% names(div) || nrow(div) == 0) {
      cli::cli_abort(c("!" = "No divide contains point ({.val {xy[1]}}, {.val {xy[2]}})."))
    }
    cli::cli_alert_info("Point resolved to divide {div$divide_id[[1]]}")
    if ("flowpath_id" %in% names(div)) {
      origin$fp <- as.character(stats::na.omit(div$flowpath_id))
      rows <- .from_network(list(.p_in("flowpath_id", origin$fp)))
    } else {
      rows <- .from_network(list(.p_in("divide_id", div$divide_id[[1]])))
      origin$fp <- unique(stats::na.omit(as.character(rows$flowpath_id)))
    }
  }
  if (!is.null(rows) && "flowline_id" %in% names(rows)) {
    origin$fl <- unique(stats::na.omit(rows$flowline_id))
  }

  if (!length(origin$fp) && !length(origin$fl)) {
    cli::cli_abort(c("!" = "Could not locate the origin in this fabric."))
  }

  # ---- upstream ids: index first, else walk ---------------------------------
  ctx <- if (isTRUE(index)) subset_by_index(store, origin, terminus, verbose = verbose) else NULL

  if (is.null(ctx)) {
    # Walk the network: a recursive SQL query for GeoPackages, a cached
    # igraph for other stores. Both follow flowline_toid (not nexuses, which
    # older fabrics don't list completely).
    if (is.null(walk_layer)) {
      cli::cli_abort(c(
        "!" = "This fabric has no usable upstream index, no {.strong network} layer and no {.code flowpath_toid} to traverse."
      ))
    }
    has_vpuid <- "vpuid" %in% net_cols
    origin_fp_id <- origin$fp[[1]]
    if (length(origin$fp) > 1L) {
      cli::cli_alert_info("Origin matches {length(origin$fp)} flowpaths; traversing from {.val {origin_fp_id}}.")
    }
    roots <- if (terminus == "outlet") outlet_roots(store, origin_fp_id) else origin_fp_id
    # each root walks within its own VPU (an outlet's tributaries can come
    # from a neighbouring one)
    root_vpu <- if (has_vpuid) {
      v <- store_select(store, walk_layer, list(.p_in("flowpath_id", roots)),
        cols = c("flowpath_id", "vpuid"), geometry = FALSE
      )
      as.character(v$vpuid[match(roots, v$flowpath_id)])
    } else {
      rep(NA_character_, length(roots))
    }
    cli::cli_alert_info("Origin: {origin_fp_id} (VPU: {root_vpu[1]}); traversing the network")
    vpu_sub <- do.call(rbind, lapply(seq_along(roots), function(i) {
      store_upstream_ids(store, roots[i], root_vpu[i], has_vpuid, cache = cache, layer = walk_layer)
    }))
    ctx <- .ctx_from_traversal(vpu_sub)
  } else {
    cli::cli_alert_info("Origin: {ctx$origin_fp %||% origin$fp[1]}; using the upstream index")
  }

  cli::cli_alert_info("Upstream: {length(ctx$fp_ids)} flowpaths, {length(ctx$div_ids)} divides")

  # ---- select requested layers ----------------------------------------------
  out <- list()
  wheres <- list()
  rowids <- list()
  for (layer in lyrs) {
    if (!store_has_layer(store, layer)) {
      if (verbose) {
        cli::cli_alert_info("Layer {.strong {layer}} is not in this fabric; skipped.")
      }
      next
    }
    preds <- layer_predicates(layer, store_layer_cols(store, layer), ctx,
      range_ok = store_range_ok(store, layer)
    )
    out[[layer]] <- store_select(store, layer, preds)
    wheres[[layer]] <- .where_sql(preds)
    rowids[layer] <- list(attr(out[[layer]], "rowid"))
    attr(out[[layer]], "rowid") <- NULL

    if (layer %in% c("flowpaths", "flowlines", "divides", "nexus", "hydrolocations", "pois", "events", "lakes")) {
      out[[layer]] <- .to_sf_if_geom(out[[layer]], crs = crs %||% store_layer_crs(store, layer))
    }
  }

  if (check) {
    hfutils::hf_check_invariants(
      "ngen",
      flowpaths = out[["flowpaths"]],
      divides   = out[["divides"]],
      nexus     = out[["nexus"]],
      strict    = FALSE
    )
  }

  if (!missing(outfile) && !is.null(outfile)) {
    written <- if (.gpkg_can_copy(store, names(out))) {
      .gpkg_write_subset(store, outfile, wheres, out, rowids = rowids, verbose = verbose)
    } else {
      hfutils::write_hydrofabric(out, outfile, enforce_dm = FALSE)
    }
    if (isTRUE(optimize)) {
      try(optimize_gpkg(written, verbose = verbose), silent = !verbose)
    }
    invisible(out)
  } else {
    out
  }
}
