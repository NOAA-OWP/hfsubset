## hfsubset() against the three ways a fabric carries (or lacks) the upstream
## index. See helper-fabric.R for the network.

run <- function(...) suppressMessages(hfsubset(...))

expect_upstream_of_fp3 <- function(x) {
  expect_equal(.ids(x, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-3", "fp-5"))
  expect_equal(.ids(x, "divides", "divide_id"), c("cat-1", "cat-2", "cat-3", "cat-5"))
  expect_equal(.ids(x, "flowlines", "flowline_id"),
    as.character(sort(c(11, 12, 21, 22, 31, 32, 51, 52))))
  expect_equal(.ids(x, "network", "flowline_id"),
    as.character(sort(c(11, 12, 21, 22, 31, 32, 51, 52))))
  expect_equal(.ids(x, "nexus", "nexus_id"), c("nex-2", "nex-3", "nex-4"))
  expect_equal(.ids(x, "pois", "poi_id"), c("1", "2"))
  expect_equal(.ids(x, "hydrolocations", "poi_id"), c("1", "2"))
  expect_equal(nrow(x[["flowpath-attributes"]]), 4L)
  expect_equal(nrow(x[["flowline-attributes"]]), 8L)
  expect_s3_class(x$flowpaths, "sf")
  expect_equal(sf::st_crs(x$flowpaths)$epsg, 5070L)
}

test_that("NWE-style fabric (flowline-grain index) subsets across the VPU seam", {
  g <- .fabric("nwe")
  expect_upstream_of_fp3(run(g, id = "fp-3"))
})

test_that("OWP-style fabric (flowpath-grain copy, open flowline seam) subsets across the seam", {
  g <- .fabric("owp")
  expect_upstream_of_fp3(run(g, id = "fp-3"))
})

test_that("a fabric without an index falls back to traversal", {
  g <- .fabric("none")
  expect_upstream_of_fp3(run(g, id = "fp-3"))
})

test_that("index and traversal agree where the flowline network is connected", {
  g <- .fabric("nwe")
  for (o in paste0("fp-", 1:5)) {
    a <- run(g, id = o)
    b <- run(g, id = o, index = FALSE)
    for (l in c("flowpaths", "flowlines", "divides", "nexus", "network")) {
      key <- c(flowpaths = "flowpath_id", flowlines = "flowline_id",
        divides = "divide_id", nexus = "nexus_id", network = "flowline_id")[[l]]
      expect_equal(.ids(a, l, key), .ids(b, l, key), label = paste(o, l))
    }
  }
})

test_that("on the OWP-style fabric the index reaches what flowline traversal cannot", {
  g <- .fabric("owp")
  # The flowline seam 22 -> 31 is open, so a walk up the flowline graph stops
  # at the VPU boundary; the flowpath-grain index does not.
  walk <- run(g, id = "fp-4", index = FALSE)
  idx  <- run(g, id = "fp-4")
  expect_false("fp-1" %in% walk$flowpaths$flowpath_id)
  expect_equal(.ids(idx, "flowpaths", "flowpath_id"), paste0("fp-", 1:5))
})

test_that("a gage resolves by exact hydrolocation reference, not by prefix", {
  g <- .fabric("nwe")
  x <- run(g, gage = "01234567")
  expect_equal(.ids(x, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-3", "fp-5"))
  y <- run(g, gage = "012345678")
  expect_equal(.ids(y, "flowpaths", "flowpath_id"), "fp-5")
  z <- run(g, hl_reference = "huc12-1")
  expect_equal(.ids(z, "flowpaths", "flowpath_id"), .ids(x, "flowpaths", "flowpath_id"))
})

test_that("a reference id spanning flowpaths subsets from the most downstream", {
  for (style in c("nwe", "owp")) {
    x <- run(.fabric(style), comid = 777)
    expect_equal(.ids(x, "flowpaths", "flowpath_id"), paste0("fp-", 1:5), label = style)
  }
})

test_that("a point resolves through its divide", {
  g <- .fabric("nwe")
  # cat-3 covers x in [3000, 4000] m (EPSG:5070)
  x <- run(g, xy = c(3500, 500), crs = 5070)
  expect_equal(.ids(x, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-3", "fp-5"))
})

test_that("a stale index is detected and traversal takes over", {
  g <- .fabric("nwe")
  con <- DBI::dbConnect(RSQLite::SQLite(), g)
  trg <- DBI::dbGetQuery(con, "SELECT name FROM sqlite_master WHERE type='trigger' AND tbl_name='flowpaths'")
  for (t in trg$name) DBI::dbExecute(con, sprintf('DROP TRIGGER "%s"', t))
  DBI::dbExecute(con, "UPDATE flowpaths SET num_upstreams = num_upstreams + 1 WHERE flowpath_id = 'fp-3'")
  DBI::dbDisconnect(con)
  expect_message(x <- hfsubset(g, id = "fp-3"), "stale")
  expect_equal(.ids(x, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-3", "fp-5"))
})

test_that("a written subset carries an index of its own scope", {
  g <- .fabric("nwe")
  out <- withr::local_tempfile(fileext = ".gpkg")
  run(g, id = "fp-3", outfile = out)
  fp <- sf::st_drop_geometry(sf::st_read(out, "flowpaths", quiet = TRUE))
  expect_equal(max(fp$num_upstreams), 3L)
  expect_equal(.ids(run(out, id = "fp-2"), "flowpaths", "flowpath_id"), c("fp-1", "fp-2"))
})

test_that("subsetting never writes to the source", {
  for (style in c("none", "nwe")) {
    g <- .fabric(style)
    before <- tools::md5sum(g)
    Sys.chmod(g, "0444")
    x <- run(g, id = "fp-3", outfile = withr::local_tempfile(fileext = ".gpkg"))
    y <- run(g, id = "fp-3", index = FALSE)
    Sys.chmod(g, "0644")
    expect_equal(.ids(x, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-3", "fp-5"))
    expect_equal(.ids(y, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-3", "fp-5"))
    expect_identical(tools::md5sum(g), before, label = style)
  }
})

test_that("a written subset is a copy of the source rows with its own index", {
  g <- .fabric("nwe")
  out <- withr::local_tempfile(fileext = ".gpkg")
  x <- run(g, id = "fp-3", outfile = out)
  lyr <- sf::st_layers(out)
  expect_true(all(c("flowpath-attributes", "flowline-attributes") %in% lyr$name)) # names kept
  expect_equal(lyr$features[lyr$name == "flowpaths"], 4)
  con <- DBI::dbConnect(RSQLite::SQLite(), out)
  on.exit(DBI::dbDisconnect(con))
  n_rt <- DBI::dbGetQuery(con, "SELECT count(*) n FROM rtree_flowpaths_geom")$n
  expect_equal(n_rt, 4)
  fl <- DBI::dbGetQuery(con, "SELECT flowline_id, upstream_id, num_upstreams FROM flowlines")
  expect_equal(max(fl$num_upstreams), nrow(fl) - 1) # flowline 32 is the outlet of all 8
  expect_false("upstream_id" %in% DBI::dbListFields(con, "hydrolocations")) # schema kept
})

test_that("terminus = 'outlet' takes every tributary of the origin's nexus", {
  # fp-2 and fp-5 both drain to nex-3.
  for (style in c("nwe", "owp", "none")) {
    g <- .fabric(style)
    for (ix in c(TRUE, FALSE)) {
      lab <- paste(style, if (ix) "index" else "walk")
      f <- run(g, id = "fp-2", index = ix)
      o <- run(g, id = "fp-2", index = ix, terminus = "outlet")
      expect_equal(.ids(f, "flowpaths", "flowpath_id"), c("fp-1", "fp-2"), label = lab)
      expect_equal(.ids(o, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-5"), label = lab)
      expect_equal(.ids(o, "divides", "divide_id"), c("cat-1", "cat-2", "cat-5"), label = lab)
      expect_equal(.ids(o, "nexus", "nexus_id"), c("nex-2", "nex-3"), label = lab)
      expect_equal(.ids(o, "flowlines", "flowline_id"),
        as.character(c(11, 12, 21, 22, 51, 52)), label = lab)
    }
  }
})

test_that("terminus = 'outlet' from a gage takes the whole confluence", {
  g <- .fabric("nwe")
  x <- run(g, gage = "012345678", terminus = "outlet") # the gage on fp-5
  expect_equal(.ids(x, "flowpaths", "flowpath_id"), c("fp-1", "fp-2", "fp-5"))
})

test_that("terminus = 'outlet' at a terminal nexus is the same as 'feature'", {
  g <- .fabric("nwe")
  f <- run(g, id = "fp-4")
  o <- run(g, id = "fp-4", terminus = "outlet")
  expect_equal(.ids(o, "flowpaths", "flowpath_id"), .ids(f, "flowpaths", "flowpath_id"))
})

test_that("an outlet subset written to a file carries one index per tributary", {
  g <- .fabric("nwe")
  out <- withr::local_tempfile(fileext = ".gpkg")
  run(g, id = "fp-2", terminus = "outlet", outfile = out)
  fp <- sf::st_drop_geometry(sf::st_read(out, "flowpaths", quiet = TRUE))
  expect_setequal(fp$flowpath_id, c("fp-1", "fp-2", "fp-5"))
  # two outlets in the subset: fp-2 (with fp-1) and fp-5
  expect_equal(sort(fp$num_upstreams), c(0L, 0L, 1L))
})

test_that("a reference fabric (no network layer) is walked along flowpath_toid", {
  # Reference schema: integer flowpath ids, flowpath_toid names a flowpath,
  # REAL flowpath_id on hydrolocations. 100000 -> 200000 -> 300000 (outlet),
  # 400000 -> 200000; 500000 drains elsewhere.
  g <- withr::local_tempfile(fileext = ".gpkg")
  id <- c(100000L, 200000L, 300000L, 400000L, 500000L)
  fp <- data.frame(flowpath_id = id, flowpath_toid = c(200000L, 300000L, 0L, 200000L, 0L),
    divide_id = id, vpuid = "02")
  line <- function(i) sf::st_linestring(rbind(c(i, 0), c(i + 1, 1)))
  sq <- function(i) sf::st_polygon(list(rbind(c(i, 0), c(i + 1, 0), c(i + 1, 1), c(i, 1), c(i, 0))))
  sf::st_write(sf::st_sf(fp, geom = sf::st_sfc(lapply(1:5, line), crs = 5070)), g, "flowpaths", quiet = TRUE)
  sf::st_write(sf::st_sf(data.frame(divide_id = id, flowpath_id = id),
    geom = sf::st_sfc(lapply(1:5, sq), crs = 5070)), g, "divides", quiet = TRUE)
  sf::st_write(sf::st_sf(data.frame(flowpath_id = 200000, hl_reference = "nwis-01234567"),
    geom = sf::st_sfc(sf::st_point(c(2, 0)), crs = 5070)), g, "hydrolocations", quiet = TRUE)

  want <- c("100000", "200000", "400000")
  x <- run(g, gage = "01234567")
  expect_equal(.ids(x, "flowpaths", "flowpath_id"), want)
  expect_equal(.ids(x, "divides", "divide_id"), want)
  expect_equal(.ids(run(g, id = "300000"), "flowpaths", "flowpath_id"), sort(c(want, "300000")))

  out <- withr::local_tempfile(fileext = ".gpkg")
  run(g, gage = "01234567", outfile = out)
  expect_equal(sort(as.character(sf::st_read(out, "flowpaths", quiet = TRUE)$flowpath_id)), want)
})

test_that("an indexed upstream_id gives the same subset as the id lists", {
  for (style in c("nwe", "owp")) {
    g <- .fabric(style)
    a <- run(g, id = "fp-3", terminus = "outlet")
    con <- DBI::dbConnect(RSQLite::SQLite(), g)
    for (l in c("flowpaths", "flowlines", "divides", "network", "pois")) {
      DBI::dbExecute(con, sprintf('CREATE INDEX "ix_%s_u" ON "%s"(upstream_id)', l, l))
    }
    DBI::dbDisconnect(con)
    s <- hfsubset:::ogr_store(g)
    expect_true(hfsubset:::store_range_ok(s, "flowlines"), label = style)
    hfsubset:::store_close(s)
    b <- run(g, id = "fp-3", terminus = "outlet")
    for (l in c("flowpaths", "flowlines", "divides", "nexus", "network", "pois")) {
      k <- c(flowpaths = "flowpath_id", flowlines = "flowline_id", divides = "divide_id",
        nexus = "nexus_id", network = "flowline_id", pois = "poi_id")[[l]]
      expect_equal(.ids(b, l, k), .ids(a, l, k), label = paste(style, l))
    }
  }
})
