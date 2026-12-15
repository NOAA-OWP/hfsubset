# Changelog

## hfsubset (development version)

- POIs are selected by flowpath. Their copy of the upstream index is
  stale in the NWM v4 and NWE 1.0 deliveries, so selecting them by range
  missed some and took others from outside the subset.
- An `upstream_id` range is only used on layers where that column is
  indexed. On the delivered fabrics, which index it on `flowpaths` only,
  large subsets are many times faster (10k flowpaths: minutes to about 3
  s).
- Progress messages (“Origin”, “Upstream”, the store type) only print
  with `verbose = TRUE`.
- Needs R 4.1 and hfutils 0.4.5.
- A reference fabric, which has no `network` layer, is walked along its
  flowpaths (`flowpath_id` -\> `flowpath_toid`), so
  [`hfsubset()`](https://lynker-spatial.github.io/hfsubset/reference/hfsubset.md)
  subsets a reference by `gage`, `hl_reference` or `id` again. A REAL
  `flowpath_id` on hydrolocations no longer prints as scientific
  notation (`1e+05`).
- [`hfsubset()`](https://lynker-spatial.github.io/hfsubset/reference/hfsubset.md)
  uses the fabric’s upstream index (`upstream_id`, `num_upstreams`) when
  it has one. A subset is now a few range queries, and it crosses VPU
  boundaries in merged domains. Works with both the flowpath index (NWM
  v4 / OWP) and the flowline index (NWE). Falls back to walking the
  network if the index is missing or stale; `index = FALSE` forces the
  walk.
- GeoPackage layers are read with SQLite and wk instead of GDAL: same
  output, 3-40x faster.
- `outfile` copies the selected rows straight from a GeoPackage source
  and recomputes the upstream index for the subset. Layer names and
  schemas match the source, so `flowpath-attributes` is no longer
  renamed `flowpath_attributes` and no index columns are added to tables
  without them. Other sources still write through
  [`hfutils::write_hydrofabric()`](https://lynker-spatial.github.io/hfutils/reference/write_hydrofabric.html).
- The source file is opened read-only. The network walk used to add an
  index to it.
- New `terminus` argument. `"feature"` (default) subsets the requested
  flowpath and everything upstream of it. `"outlet"` subsets everything
  that drains to the point it drains to (its nexus, often a gage or
  POI), so the other tributaries joining there are included.
- `gage` and `hl_reference` match the full reference: `nwis-0123456` no
  longer matches `nwis-01234567`.
- `comid` reads `reference_id` (or `hf_id`). One that spans several
  flowpaths subsets from the most downstream.
- Default `lyrs` adds `lakes` and `flowline-attributes`.
- GeoParquet layers read their CRS from the file instead of assuming
  EPSG:5070, which was wrong for Alaska, Hawaii, PRVI and Guam.
- Tests cover NWE-style, OWP-style and unindexed fabrics.
- Dropped tidyr. RSQLite and wk are now imports.

## hfsubset 0.2

- Subsetting works against both GeoPackage (OGR) and GeoParquet stores,
  with upstream network traversal from an origin `id`, `comid`, or
  `hl_reference`.
- Optional `check = TRUE` runs
  `hfutils::hf_check_invariants("ngen", ...)` on the returned subset
  (warnings only; does not stop).
- Lynker Spatial pkgdown site with cross-stack navigation.
- Removed the bundled `ref_net` dataset (~6 MB). It was a vestige of the
  pre-store architecture and is no longer consumed: origin resolution
  and upstream traversal now run against the OGR/Arrow/Lynker Spatial
  stores. Dropping it also keeps the Apache-2.0 code separate from the
  ODbL-tracked fabric data.
