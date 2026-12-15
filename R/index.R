# Subsetting with the upstream index.
#
# Fabrics from hfrefactor carry `upstream_id` (u) and `num_upstreams` (k).
# Everything upstream of a feature, itself included, has upstream_id in
# [u, u + k]. So a subset is a range query, not a graph walk. The index covers
# the whole file, so it crosses VPU boundaries.
#
# There are two indexes, numbered separately:
#   - flowpaths, copied to divides and pois
#   - flowlines and network: a copy of the flowpath index (NWM v4 / OWP) or
#     their own flowline index (NWE and current builds). We tell which by
#     looking at the origin's flowlines.

# ---- predicates --------------------------------------------------------------
# A layer's rows are the OR of these: a range on a column, or set membership.

.p_range <- function(lo, hi, col = "upstream_id") {
  list(type = "range", col = col, lo = as.integer(lo), hi = as.integer(hi))
}

.p_like <- function(col, pattern) list(type = "like", col = col, pattern = pattern)

.p_in <- function(col, vals) {
  vals <- unique(vals[!is.na(vals)])
  list(type = "in", col = col, vals = vals)
}

.sql_lit <- function(v) {
  if (is.numeric(v)) {
    format(v, scientific = FALSE, trim = TRUE)
  } else {
    sprintf("'%s'", gsub("'", "''", as.character(v), fixed = TRUE))
  }
}

.pred_sql <- function(p) {
  q <- sprintf('"%s"', p$col)
  if (p$type == "range") {
    sprintf("(%s BETWEEN %d AND %d)", q, p$lo, p$hi)
  } else if (p$type == "like") {
    sprintf("%s LIKE %s", q, .sql_lit(paste0("%", p$pattern, "%")))
  } else if (!length(p$vals)) {
    "0"
  } else {
    sprintf("%s IN (%s)", q, paste(.sql_lit(p$vals), collapse = ", "))
  }
}

.where_sql <- function(preds) {
  preds <- Filter(Negate(is.null), preds)
  if (!length(preds)) {
    return("0")
  }
  paste(vapply(preds, .pred_sql, character(1)), collapse = " OR ")
}

.pred_expr <- function(p) {
  col <- rlang::sym(p$col)
  if (p$type == "range") {
    rlang::expr((!!col >= !!p$lo) & (!!col <= !!p$hi))
  } else if (p$type == "like") {
    rlang::expr(grepl(!!p$pattern, !!col, fixed = TRUE))
  } else {
    rlang::expr(!!col %in% !!p$vals)
  }
}

.filter_preds <- function(tbl, preds) {
  preds <- Filter(Negate(is.null), preds)
  preds <- Filter(function(p) p$type != "in" || length(p$vals) > 0, preds)
  if (!length(preds)) {
    return(utils::head(tbl, 0L))
  }
  e <- Reduce(function(a, b) rlang::expr(!!a | !!b), lapply(preds, .pred_expr))
  dplyr::filter(tbl, !!e)
}

# ---- store_select ------------------------------------------------------------

#' Read the rows of a layer that match any predicate
#'
#' @param store A store object.
#' @param layer Layer name.
#' @param preds List of predicates (`.p_range()` / `.p_in()`), OR-ed together.
#' @param cols Optional column names to return. With `geometry = FALSE` only
#'   these are read.
#' @param geometry Logical. `FALSE` reads attributes only.
#' @returns A data.frame (or `sf` for spatial layers when `geometry = TRUE`).
#' @keywords internal
store_select <- function(store, layer, preds, cols = NULL, geometry = TRUE, ...) {
  UseMethod("store_select")
}

#' @keywords internal
store_select.default <- function(store, layer, preds, cols = NULL, geometry = TRUE, ...) {
  q <- .filter_preds(store_get_layer(store, layer), preds)
  if (!is.null(cols)) {
    q <- dplyr::select(q, dplyr::any_of(cols))
  }
  dplyr::collect(q)
}

#' @keywords internal
#
# GeoPackages are read with SQLite (see gpkg.R); other OGR sources use GDAL.
store_select.ogr_store <- function(store, layer, preds, cols = NULL, geometry = TRUE, ...) {
  where <- .where_sql(preds)
  if (!isTRUE(geometry)) {
    have <- store_layer_cols(store, layer)
    sel <- if (is.null(cols)) have else intersect(cols, have)
    d <- DBI::dbGetQuery(.ogr_con(store), sprintf(
      'SELECT %s FROM "%s" WHERE %s',
      paste(sprintf('"%s"', sel), collapse = ", "), layer, where
    ))
    info <- .gpkg_layer_info(store, layer)
    return(if (is.list(info)) .gpkg_coerce(d, info$types) else d)
  }
  direct <- .gpkg_read(store, layer, where)
  if (!is.null(direct)) {
    return(direct)
  }
  sf::st_read(store$src,
    query = sprintf('SELECT * FROM "%s" WHERE %s', layer, where),
    quiet = TRUE
  )
}

# ---- index detection ---------------------------------------------------------

#' Can a layer be selected by an `upstream_id` range without a full scan?
#'
#' In a GeoPackage, only if `upstream_id` is indexed. A range OR-ed with an id
#' list on an unindexed column makes SQLite read the whole table, geometry
#' included; the delivered fabrics index it on `flowpaths` only. Other stores
#' always say yes (Parquet prunes row groups by range).
#'
#' @param store A store object.
#' @param layer Layer name.
#' @returns Logical.
#' @keywords internal
store_range_ok <- function(store, layer) {
  UseMethod("store_range_ok")
}

#' @keywords internal
store_range_ok.default <- function(store, layer) TRUE

#' @keywords internal
store_range_ok.ogr_store <- function(store, layer) {
  key <- paste0("range_ok:", layer)
  if (!is.null(store$env$cols[[key]])) {
    return(store$env$cols[[key]])
  }
  lead <- tryCatch(DBI::dbGetQuery(.ogr_con(store), sprintf(
    "SELECT ii.name FROM pragma_index_list('%s') il, pragma_index_info(il.name) ii WHERE ii.seqno = 0",
    gsub("'", "''", layer)
  ))$name, error = function(e) character())
  ok <- "upstream_id" %in% lead
  store$env$cols[[key]] <- ok
  ok
}

.has_index <- function(store, layer) {
  store_has_layer(store, layer) &&
    all(c("upstream_id", "num_upstreams") %in% store_layer_cols(store, layer))
}

# Which index `flowlines` carries. If it's a copy of the flowpath index, all
# of the origin's flowlines share the flowpath's (u, k); a flowline index
# gives each its own.
.flowline_grain <- function(own, u, k) {
  own <- own[!is.na(own$upstream_id), , drop = FALSE]
  if (!nrow(own)) {
    return(NA_character_)
  }
  eq <- own$upstream_id == u & own$num_upstreams == k
  if (all(eq)) {
    "flowpath"
  } else if (!any(eq) && !anyDuplicated(own$upstream_id)) {
    "flowline"
  } else {
    NA_character_ # mixed (e.g. stale values): select by flowpath membership
  }
}

# ---- index plan --------------------------------------------------------------

#' Find what is upstream of an origin using the index
#'
#' Returns `NULL` if there is no index, or if it is stale (a flowpath range
#' doesn't hold `num_upstreams + 1` rows). The caller then walks the network.
#'
#' @param store    A store object.
#' @param origin   List of candidate `fp` (flowpath) and `fl` (flowline) ids.
#'   If there are several, the most downstream one is used.
#' @param terminus `"feature"`: the origin and everything upstream of it.
#'   `"outlet"`: everything draining to the point the origin drains to (its
#'   nexus), so other tributaries joining there are included.
#' @param verbose  Logical.
#' @returns The id sets and ranges for the subset.
#' @keywords internal
subset_by_index <- function(store, origin, terminus = "feature", verbose = FALSE) {
  fp_idx <- .has_index(store, "flowpaths")
  fl_idx <- .has_index(store, "flowlines") &&
    "flowline_id" %in% store_layer_cols(store, "flowlines")
  if (!fp_idx && !fl_idx) {
    return(NULL)
  }

  origin_fp <- NULL
  if (fp_idx && length(origin$fp)) {
    a <- store_select(store, "flowpaths", list(.p_in("flowpath_id", origin$fp)),
      cols = c("flowpath_id", "upstream_id", "num_upstreams"), geometry = FALSE
    )
    a <- a[!is.na(a$upstream_id) & !is.na(a$num_upstreams), , drop = FALSE]
    if (!nrow(a)) {
      return(NULL)
    }
    a <- a[which.max(a$num_upstreams), , drop = FALSE]
    if (length(unique(origin$fp)) > 1L) {
      cli::cli_alert_info(
        "Origin matches {length(unique(origin$fp))} flowpaths; using the most downstream, {.val {a$flowpath_id}}."
      )
    }
    origin_fp <- a$flowpath_id
    roots <- if (terminus == "outlet") outlet_roots(store, origin_fp) else origin_fp
    parts <- lapply(roots, function(r) .index_from_flowpath(store, r, fl_idx))
  } else if (fl_idx && (length(origin$fl) || length(origin$fp))) {
    own <- store_select(store, "flowlines",
      list(.p_in("flowline_id", origin$fl), .p_in("flowpath_id", origin$fp)),
      cols = c("flowline_id", "flowline_toid", "upstream_id", "num_upstreams"),
      geometry = FALSE
    )
    own <- own[!is.na(own$upstream_id) & !is.na(own$num_upstreams), , drop = FALSE]
    if (!nrow(own)) {
      return(NULL)
    }
    o <- own[which.max(own$num_upstreams), , drop = FALSE]
    roots <- o$flowline_id
    if (terminus == "outlet" && !.is_outlet_id(o$flowline_toid)) {
      sib <- store_select(store, "flowlines", list(.p_in("flowline_toid", o$flowline_toid)),
        cols = "flowline_id", geometry = FALSE
      )
      roots <- unique(c(roots, sib$flowline_id))
    }
    parts <- lapply(roots, function(r) .index_from_flowline(store, r))
  } else {
    return(NULL)
  }
  if (any(vapply(parts, is.null, logical(1)))) {
    return(NULL)
  }
  ctx <- .merge_ctx(parts)
  ctx$origin_fp <- origin_fp
  if (verbose) {
    cli::cli_alert_info(
      "Upstream index: {length(ctx$fp_ids)} flowpath(s), {length(ctx$fl_ids)} flowline(s); flowline index on the {ctx$grain %||% 'unknown'} grain."
    )
  }
  ctx
}

# A toid that means "no downstream feature".
.is_outlet_id <- function(x) is.na(x) | as.character(x) %in% c("", "0")

#' Flowpaths that drain to the same point as `fp`
#'
#' Every flowpath whose `flowpath_toid` equals `fp`'s, including `fp`. Used for
#' `terminus = "outlet"`. A flowpath with no downstream returns itself.
#'
#' @param store A store object.
#' @param fp    A flowpath id.
#' @returns Character vector of flowpath ids.
#' @keywords internal
outlet_roots <- function(store, fp) {
  layer <- if (store_has_layer(store, "flowpaths") &&
    "flowpath_toid" %in% store_layer_cols(store, "flowpaths")) "flowpaths" else "network"
  to <- store_select(store, layer, list(.p_in("flowpath_id", fp)),
    cols = "flowpath_toid", geometry = FALSE
  )$flowpath_toid
  to <- unique(to[!.is_outlet_id(to)])
  if (!length(to)) {
    return(as.character(fp))
  }
  sib <- store_select(store, layer, list(.p_in("flowpath_toid", to)),
    cols = "flowpath_id", geometry = FALSE
  )$flowpath_id
  unique(c(as.character(fp), as.character(stats::na.omit(sib))))
}

# Subset context for one flowpath and everything upstream of it, from the
# index. NULL if its range is stale.
.index_from_flowpath <- function(store, fp, fl_idx) {
  fp_cols <- c("flowpath_id", "flowpath_toid", "divide_id", "poi_id", "lake_id")
  fl_cols <- c("flowline_id", "flowpath_id", "lake_id")
  a <- store_select(store, "flowpaths", list(.p_in("flowpath_id", fp)),
    cols = c("flowpath_id", "upstream_id", "num_upstreams"), geometry = FALSE
  )
  a <- a[!is.na(a$upstream_id) & !is.na(a$num_upstreams), , drop = FALSE]
  if (nrow(a) != 1L) {
    return(NULL)
  }
  u <- a$upstream_id
  k <- a$num_upstreams
  fps <- store_select(store, "flowpaths", list(.p_range(u, u + k)),
    cols = fp_cols, geometry = FALSE
  )
  if (nrow(fps) != k + 1L) {
    cli::cli_alert_warning(c(
      "The upstream index of {.val {fp}} names {k + 1} flowpaths but ",
      "the range holds {nrow(fps)}; it is stale. Falling back to traversal."
    ))
    return(NULL)
  }
  ctx <- list(fp_range = list(c(u, u + k)), grain = NA_character_)
  if (fl_idx) {
    own <- store_select(store, "flowlines", list(.p_in("flowpath_id", fp)),
      cols = c("flowline_id", "upstream_id", "num_upstreams"), geometry = FALSE
    )
    ctx$grain <- .flowline_grain(own, u, k)
    ctx$fl_preds <- if (identical(ctx$grain, "flowline") && store_range_ok(store, "flowlines")) {
      o <- own[which.max(own$num_upstreams), , drop = FALSE]
      # Also take the flowlines of every upstream flowpath, so an
      # unconnected flowline seam can't drop reaches.
      list(
        .p_range(o$upstream_id, o$upstream_id + o$num_upstreams),
        .p_in("flowpath_id", fps$flowpath_id)
      )
    } else {
      # By flowpath: a copied flowpath index can be stale in older per-VPU
      # files, and an unindexed flowline range would scan the whole layer.
      # The flowpath ids select the same flowlines on a consistent fabric.
      list(.p_in("flowpath_id", fps$flowpath_id))
    }
  } else {
    ctx$fl_preds <- list(.p_in("flowpath_id", fps$flowpath_id))
  }
  fls <- if (store_has_layer(store, "flowlines")) {
    store_select(store, "flowlines", ctx$fl_preds, cols = fl_cols, geometry = FALSE)
  }
  .ctx_ids(ctx, fps, fls)
}

# Same, for a flowline in a fabric with only a flowline index.
.index_from_flowline <- function(store, fl) {
  fp_cols <- c("flowpath_id", "flowpath_toid", "divide_id", "poi_id", "lake_id")
  fl_cols <- c("flowline_id", "flowpath_id", "lake_id")
  o <- store_select(store, "flowlines", list(.p_in("flowline_id", fl)),
    cols = c("flowline_id", "upstream_id", "num_upstreams"), geometry = FALSE
  )
  o <- o[!is.na(o$upstream_id) & !is.na(o$num_upstreams), , drop = FALSE]
  if (nrow(o) != 1L) {
    return(NULL)
  }
  ctx <- list(fp_range = NULL, grain = "flowline",
    fl_preds = list(.p_range(o$upstream_id, o$upstream_id + o$num_upstreams)))
  fls <- store_select(store, "flowlines", ctx$fl_preds, cols = fl_cols, geometry = FALSE)
  if (nrow(fls) != o$num_upstreams + 1L) {
    cli::cli_alert_warning(c(
      "The upstream index of flowline {.val {fl}} names ",
      "{o$num_upstreams + 1} flowlines but the range holds {nrow(fls)}; it is ",
      "stale. Falling back to traversal."
    ))
    return(NULL)
  }
  fps <- data.frame(flowpath_id = unique(stats::na.omit(fls$flowpath_id)))
  if (store_has_layer(store, "flowpaths")) {
    fps <- store_select(store, "flowpaths", list(.p_in("flowpath_id", fps$flowpath_id)),
      cols = fp_cols, geometry = FALSE
    )
  }
  .ctx_ids(ctx, fps, fls)
}

.ctx_ids <- function(ctx, fps, fls) {
  .col <- function(df, nm) if (!is.null(df) && nm %in% names(df)) df[[nm]] else NULL
  ctx$fp_ids <- unique(stats::na.omit(.col(fps, "flowpath_id")))
  ctx$nex_ids <- unique(stats::na.omit(.col(fps, "flowpath_toid")))
  ctx$div_ids <- unique(stats::na.omit(.col(fps, "divide_id")))
  ctx$poi_ids <- unique(stats::na.omit(.col(fps, "poi_id")))
  ctx$fl_ids <- unique(stats::na.omit(.col(fls, "flowline_id")))
  ctx$lake_ids <- unique(stats::na.omit(c(.col(fps, "lake_id"), .col(fls, "lake_id"))))
  ctx
}

# Union of several subset contexts (one per root).
.merge_ctx <- function(parts) {
  if (length(parts) == 1L) {
    return(parts[[1]])
  }
  ids <- c("fp_ids", "nex_ids", "div_ids", "poi_ids", "fl_ids", "lake_ids")
  out <- stats::setNames(lapply(ids, function(n) unique(unlist(lapply(parts, `[[`, n)))), ids)
  out$fp_range <- unlist(lapply(parts, `[[`, "fp_range"), recursive = FALSE)
  out$fl_preds <- unlist(lapply(parts, `[[`, "fl_preds"), recursive = FALSE)
  g <- unique(vapply(parts, function(p) p$grain %||% NA_character_, character(1)))
  out$grain <- if (length(g) == 1L) g else NA_character_
  out
}

# Same output as subset_by_index(), from a network walk.
.ctx_from_traversal <- function(vpu_sub) {
  .v <- function(nm) if (nm %in% names(vpu_sub)) unique(stats::na.omit(vpu_sub[[nm]])) else NULL
  list(
    fp_range = NULL, fl_preds = NULL, grain = NA_character_,
    fp_ids = .v("flowpath_id"), nex_ids = .v("flowpath_toid"),
    div_ids = .v("divide_id"), poi_ids = .v("poi_id"),
    fl_ids = .v("flowline_id"), lake_ids = NULL
  )
}

# ---- per-layer selection -----------------------------------------------------

#' Predicates that select a layer's rows
#'
#' Uses a range where the layer has the matching index (`flowpaths`,
#' `divides`, and flowline-indexed layers); otherwise the id sets. POIs are
#' selected by flowpath: their copy of the index is stale in the NWM v4 and
#' NWE 1.0 deliveries.
#'
#' @param layer Layer name.
#' @param cols  The layer's column names.
#' @param ctx   Output of [subset_by_index()].
#' @param range_ok Use the range at all; see [store_range_ok()].
#' @returns A list of predicates (OR-ed), possibly empty.
#' @keywords internal
layer_predicates <- function(layer, cols, ctx, range_ok = TRUE) {
  has <- function(x) x %in% cols
  ranged <- function() {
    if (isTRUE(range_ok) && length(ctx$fp_range) && has("upstream_id")) {
      lapply(ctx$fp_range, function(r) .p_range(r[1], r[2]))
    }
  }
  by_fp <- function() if (has("flowpath_id")) .p_in("flowpath_id", ctx$fp_ids)
  by_fl <- function() if (has("flowline_id") && length(ctx$fl_ids)) .p_in("flowline_id", ctx$fl_ids)
  by_div <- function() if (has("divide_id") && length(ctx$div_ids)) .p_in("divide_id", ctx$div_ids)
  by_poi <- function() if (has("poi_id") && length(ctx$poi_ids)) .p_in("poi_id", ctx$poi_ids)

  out <- switch(layer,
    flowpaths = ranged() %||% list(by_fp()),
    flowlines = if (!is.null(ctx$fl_preds)) ctx$fl_preds else list(by_fp(), by_fl()),
    nexus = list(if (has("nexus_id")) .p_in("nexus_id", ctx$nex_ids)),
    divides = c(ranged() %||% list(by_div()), list(by_fp())),
    `divide-attributes` = list(by_div(), by_fp()),
    pois = ,
    hydrolocations = ,
    events = list(by_fp(), by_poi()),
    network = list(by_fl(), by_fp()),
    `flowpath-attributes` = list(by_fp()),
    `flowline-attributes` = list(by_fl()),
    lakes = list((if (has("lake_id") && length(ctx$lake_ids)) .p_in("lake_id", ctx$lake_ids)) %||% by_fp()),
    list(by_fl(), by_fp())
  )
  Filter(Negate(is.null), out)
}

# ---- origin resolution -------------------------------------------------------

#' Flowpaths with an exact `hl_reference` match
#'
#' `hl_reference` can hold several references, split by `|` (hydrolocations)
#' or `,` (network). Each is matched whole, so `nwis-0123456` does not match
#' `nwis-01234567`. Hydrolocations are checked first.
#'
#' @param store A store object.
#' @param ref   The reference, e.g. `"nwis-09112500"`.
#' @returns Character vector of flowpath ids (possibly empty).
#' @keywords internal
resolve_hl_reference <- function(store, ref) {
  for (layer in c("hydrolocations", "network")) {
    if (!store_has_layer(store, layer)) next
    cols <- store_layer_cols(store, layer)
    if (!all(c("hl_reference", "flowpath_id") %in% cols)) next
    cand <- store_select(store, layer, list(.p_like("hl_reference", ref)),
      cols = c("flowpath_id", "hl_reference"), geometry = FALSE
    )
    if (!nrow(cand)) next
    tok <- strsplit(as.character(cand$hl_reference), "[|,]")
    hit <- vapply(tok, function(t) ref %in% trimws(t), logical(1))
    fp <- unique(stats::na.omit(cand$flowpath_id[hit]))
    if (length(fp)) {
      # a reference stores flowpath_id as REAL; as.character(1e5) is "1e+05"
      return(if (is.numeric(fp)) format(fp, scientific = FALSE, trim = TRUE) else as.character(fp))
    }
  }
  character(0)
}
