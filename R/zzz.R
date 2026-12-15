# Register S3 methods for the internal `store_*` generics.
#
# The generics and methods are not exported, and some generics have no
# default method, so every method has to be registered for dispatch to work.
# Register each `generic.class` function in the namespace rather than keep a
# list by hand.
.onLoad <- function(libname, pkgname) {
  ns <- asNamespace(pkgname)
  generics <- c(
    "store_has_layer", "store_get_layer", "store_layer_cols",
    "store_locate_point", "store_upstream_ids", "store_select",
    "store_layer_crs"
  )
  pat <- paste0("^(", paste(generics, collapse = "|"), ")\\.")
  for (fn in ls(ns, pattern = pat)) {
    hit <- generics[vapply(generics, function(g) startsWith(fn, paste0(g, ".")), logical(1))]
    g   <- hit[which.max(nchar(hit))]          # longest prefix wins
    cls <- substring(fn, nchar(g) + 2L)        # text after "generic."
    registerS3method(g, cls, get(fn, envir = ns), envir = ns)
  }
}

# Columns named in dplyr filters in store_upstream_ids.default().
utils::globalVariables(c(
  "vpuid", "flowpath_id", "flowpath_toid", "flowline_id", "flowline_toid"
))
