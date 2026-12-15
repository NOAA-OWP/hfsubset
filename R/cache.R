# The network id table and igraph for each source and VPU, used by the walk on
# stores other than GeoPackage. Subsetting many gages from one fabric would
# otherwise rebuild the same graph every call.
.graph_cache <- new.env(parent = emptyenv())

.graph_cache_key <- function(store, vpu) {
  paste0(store$src %||% paste(unlist(store), collapse = "|"), "::vpu=", vpu %||% "ALL")
}

#' Clear the cached subsetting graphs
#'
#' [hfsubset()] caches each VPU's network id-table and traversal graph in memory
#' so repeated subsets over the same fabric are fast. Call this to free that
#' memory or to force a rebuild after the underlying source changes.
#'
#' @returns Number of cached entries removed, invisibly.
#' @examples
#' \dontrun{
#' # After a batch of subsets, free the cached per-VPU graphs
#' hfsubset_clear_cache()
#' }
#' @export
hfsubset_clear_cache <- function() {
  n <- length(ls(.graph_cache))
  rm(list = ls(.graph_cache), envir = .graph_cache)
  invisible(n)
}
