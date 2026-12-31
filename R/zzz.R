#' Module descriptor for `jaspBstsNg` (discovered by `jaspNg`).
#' @export
MODULE <- jaspNg::jasp_module(
  name     = "jaspBstsNg",
  version  = "0.1.0",
  analyses = list(
    bayesianStateSpace = bayesianStateSpace
  )
)

.onLoad <- function(libname, pkgname) {
  jaspNg::jasp_bind_package_metadata(asNamespace(pkgname), pkgname)
}
