
<!-- README.md is generated from README.Rmd. Please edit that file -->

# hfsubset

<!-- badges: start -->

[![License: Apache License (\>=
2)](https://img.shields.io/badge/License-Apache%20License%20%28%3E%3D%202%29-blue.svg)](https://choosealicense.com/licenses/apache-2.0/)
[![LifeCycle](https://img.shields.io/badge/lifecycle-experimental-orange)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Dependencies](https://img.shields.io/badge/dependencies-7/74-orange?style=flat)](#)
[![Website](https://github.com/lynker-spatial/hfsubset/actions/workflows/pkgdown.yaml/badge.svg)](https://github.com/lynker-spatial/hfsubset/actions/workflows/pkgdown.yaml)
<!-- badges: end -->

`hfsubset` provides a lightweight, dependency-minimal subsetting utility
for working with Lynker Spatial Hydrofabrics. It is designed to quickly
extract spatial and network subsets of large hydrologic datasets,
returning only the upstream or contributing features relevant to a
specified location.

## Overview

The function operates on a Hydrofabric GeoPackage, a standardized
container for vector-based hydrologic data layers (e.g., flowpaths,
catchments, waterbodies). Given a reference point such as an NHDPlusV2
COMID (`comid`), Hydrofabric ID (`id`), or hydrolocation reference
(`hl_reference`), it identifies and extracts all upstream features
connected through the hydrologic network.

Each output layer is returned as an `sf` object containing only features
contributing to the specified reference location. This structure makes
it straightforward to visualize, analyze, or export targeted drainage
areas without needing to process the full dataset.

An optional `outfile` parameter allows writing the subsetted layers back
to a new GeoPackage (or any OGR spec for single layer calls) for
persistent storage or sharing, or, if left NULL, allows the data to be
returned in memory.

# Inputs

    -   **src**: Path to a local Hydrofabric GeoPackage/geoparquet (typically containing layers such as flowpaths, catchments, waterbodies, etc.)
    >   **reference**: A hydrologic location identifier. This can be either:
    -   `id`: A Hydrofabric ID
    -   `comid`: An NHDPlusV2 COMID
    -   `hl_reference`: A Hydrolocation reference (`hl_reference`). A hydrolocation reference (`hl_reference`) is a standardized string that encodes both the data source and the native identifier in the form: `{source}-{native_id}`

This convention allows `hfsubset` to resolve references across multiple
hydrologic networks or catalog systems without ambiguity.

## How the subset is found

Fabrics built by
[hydrofabric](https://github.com/lynker-spatial/hydrofabric) (NWM v4 /
OWP and NWE) carry an upstream index: `upstream_id` (u) and
`num_upstreams` (k). Everything upstream of a feature has `upstream_id`
between u and u + k, so a subset is a range query instead of a network
walk. The index covers the whole file, so subsets cross VPU boundaries.

Flowlines carry either a copy of the flowpath index (NWM v4) or their
own (NWE); `hfsubset()` checks which. If the index is missing or stale
it walks the network instead (`index = FALSE` forces this).

`terminus = "outlet"` ends the subset at the point the origin drains to (its
nexus) instead of at the origin itself, so every tributary joining there is
included. Useful for a gage at a confluence.

Gages and `hl_reference` values must match exactly. A reference id that
spans several flowpaths subsets from the most downstream one.

With a GeoPackage source, `outfile` is a straight copy of the selected
rows, with the upstream index recomputed for the subset. The source is
never modified.

## Usage

``` r
library(hfsubset)
library(mapview)

x <- hfsubset(src =  glue::glue('{base_dir}/v3.0/reference_fabric.gpkg'),
              hl_reference = "nwis-07187000")
lobstr::tree(x, max_depth = 1)
hfview(x)
```

``` r
y <- hfsubset(src =  glue::glue('{base_dir}/v3.0/refactored_fabric.gpkg'),
              hl_reference = "nwis-07187000")
lobstr::tree(y, max_depth = 1)
hfview(y)
```

``` r
z <- hfsubset(src =  glue::glue('{base_dir}/CONUS/v2.2/nextgen/v2.2_conus.gpkg'),
              hl_reference = "nwis-07187000")
lobstr::tree(z, max_depth = 1)
hfview(z)
```

Or pull a subset directly from the public Lynker Spatial store, no local
file needed:

``` r
hfutils::lynker_spatial_auth()
hfsubset(src = "ls://3.0/superconus/reference",
         hl_reference = "nwis-07187000",
         lyrs = c("network", "flowpaths", "divides")) |>
  lobstr::tree(max_depth = 1)
```
