# Package-internal mutable state (the last-loaded configuration).
.edgar8k_env <- new.env(parent = emptyenv())

.onLoad <- function(libname, pkgname) {
  # Keep data.table from oversubscribing when we also parallelise with future.
  # (Workers set this to 1 explicitly; here we just avoid a surprising default.)
  invisible(NULL)
}
