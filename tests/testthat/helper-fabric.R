# A small NextGen-shaped fabric spanning two VPUs.
#
#   VPU 01:  fp-1 -> fp-2 --seam--> VPU 02:  fp-3 -> fp-4 (outlet)
#                                    fp-5 ----^
#
# Each fp-N holds flowlines N1 -> N2 (N2 its outlet), so fp-3 is fed by fp-2
# and fp-5. Flowpaths drain to nexuses (nex-N is fp-N's inlet), as in the
# delivered products.
#
# `style` picks how the upstream index is carried:
#   "nwe"  flowline-grain index on flowlines/network, seam closed at both grains
#   "owp"  flowpath-grain index copied onto flowlines/network, flowline seam
#          open (flowline 22 is a terminal), as in the NWM v4 delivery
#   "none" no index at all (older fabrics), seam closed
.build_fabric <- function(path, style = c("nwe", "owp", "none")) {
  style <- match.arg(style)
  crs <- 5070
  line <- function(i, j) sf::st_linestring(rbind(c(i, j), c(i + 1, j + 1)))
  sq <- function(i) {
    sf::st_polygon(list(rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0)) * 1000))
  }
  pt <- function(i) sf::st_point(c(i, i))

  n <- 1:5
  fp <- data.frame(
    flowpath_id = paste0("fp-", n),
    flowpath_toid = c("nex-2", "nex-3", "nex-4", "tnx-1", "nex-3"),
    divide_id = paste0("cat-", n),
    poi_id = c(NA, NA, 1L, NA, 2L),
    vpuid = c("01", "01", "02", "02", "02")
  )
  nx <- data.frame(
    nexus_id = c("nex-2", "nex-3", "nex-4", "tnx-1"),
    nexus_toid = c("fp-2", "fp-3", "fp-4", NA),
    vpuid = c("01", "02", "02", "02")
  )
  fl <- data.frame(
    flowline_id = as.integer(c(11, 12, 21, 22, 31, 32, 41, 42, 51, 52)),
    flowline_toid = as.integer(c(12, 21, 22, 31, 32, 41, 42, 0, 52, 31)),
    flowpath_id = rep(fp$flowpath_id, each = 2),
    vpuid = rep(fp$vpuid, each = 2)
  )
  if (style == "owp") fl$flowline_toid[fl$flowline_id == 22L] <- 0L # open seam

  net <- data.frame(
    flowpath_id = fl$flowpath_id,
    flowpath_toid = fp$flowpath_toid[match(fl$flowpath_id, fp$flowpath_id)],
    flowline_id = fl$flowline_id, flowline_toid = fl$flowline_toid,
    divide_id = fp$divide_id[match(fl$flowpath_id, fp$flowpath_id)],
    reference_id = as.character(100L + fl$flowline_id),
    vpuid = fl$vpuid
  )
  # one reference reach split across fp-3 and fp-4
  net$reference_id[net$flowline_id %in% c(32L, 41L)] <- "777"

  hl <- data.frame(
    poi_id = c(1L, 2L), flowpath_id = c("fp-3", "fp-5"),
    hl_reference = c("nwis-01234567|huc12-1", "nwis-012345678"), vpuid = "02"
  )
  pois <- data.frame(poi_id = c(1L, 2L), flowpath_id = c("fp-3", "fp-5"), vpuid = "02")
  fpa <- data.frame(flowpath_id = fp$flowpath_id, n = 0.05)
  fla <- data.frame(flowline_id = fl$flowline_id, n = 0.05)

  if (style != "none") {
    fi <- hfutils::hf_upstream_index(fp, nx)
    u <- stats::setNames(fi$upstream_id, fi$flowpath_id)
    k <- stats::setNames(fi$num_upstreams, fi$flowpath_id)
    stamp_fp <- function(x) {
      x$upstream_id <- unname(u[x$flowpath_id])
      x$num_upstreams <- unname(k[x$flowpath_id])
      x
    }
    fp <- stamp_fp(fp)
    pois <- stamp_fp(pois)
    if (style == "owp") {
      fl <- stamp_fp(fl)
      net <- stamp_fp(net)
    } else {
      li <- hfutils::upstream_index(
        data.frame(flowline_id = as.character(fl$flowline_id),
          flowline_toid = as.character(fl$flowline_toid)),
        id = "flowline_id", toid = "flowline_toid"
      )
      fl$upstream_id <- li$upstream_id
      fl$num_upstreams <- li$num_upstreams
      m <- match(net$flowline_id, fl$flowline_id)
      net$upstream_id <- fl$upstream_id[m]
      net$num_upstreams <- fl$num_upstreams[m]
    }
    dv_u <- fp[, c("flowpath_id", "upstream_id", "num_upstreams")]
  }

  dv <- data.frame(divide_id = fp$divide_id, flowpath_id = fp$flowpath_id, vpuid = fp$vpuid)
  if (style != "none") dv <- merge(dv, dv_u, by = "flowpath_id", sort = FALSE)

  w <- function(x, geom, layer) {
    sf::st_write(sf::st_sf(x, geom = sf::st_sfc(geom, crs = crs)), path, layer, quiet = TRUE)
  }
  w(fp, lapply(n, function(i) line(i, 0)), "flowpaths")
  w(nx, lapply(seq_len(nrow(nx)), pt), "nexus")
  w(dv, lapply(match(dv$flowpath_id, paste0("fp-", n)), sq), "divides")
  w(fl, lapply(seq_len(nrow(fl)), function(i) line(i, 1)), "flowlines")
  w(hl, lapply(1:2, pt), "hydrolocations")
  w(pois, lapply(1:2, pt), "pois")
  sf::st_write(net, path, "network", quiet = TRUE)
  sf::st_write(fpa, path, "flowpath-attributes", quiet = TRUE)
  sf::st_write(fla, path, "flowline-attributes", quiet = TRUE)
  path
}

.fabric <- function(style) {
  .build_fabric(withr::local_tempfile(fileext = ".gpkg", .local_envir = parent.frame()), style)
}

.ids <- function(x, layer, col) sort(unique(as.character(x[[layer]][[col]])))
