# Create a lazy OGR store

Reads layer names and CRS once, and caches column names, so a subset
doesn't reopen the file for each lookup. Queries share one read-only
SQLite connection, closed by
[`store_close()`](https://lynker-spatial.github.io/hfsubset/reference/store_close.md).

## Usage

``` r
ogr_store(src)
```

## Arguments

- src:

  Source URI
