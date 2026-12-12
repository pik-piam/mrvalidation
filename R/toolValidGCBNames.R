#' @title toolValidGCBNames
#' @description Names land-use change CO2 emissions of a Global Carbon Budget release for the validation file:
#' model with release, variable with unit, scenario "historical".
#' @param out magpie object with the third dimension model.variable
#' @param release name of the release, e.g. "GCB2026"
#' @param unit unit, added to the variable names
#' @return magpie object with the third dimension scenario.model.variable
#' @author Florian Humpenoeder
#' @seealso \code{\link{calcValidGCB2026}}, \code{\link{calcValidGCB2025}}
toolValidGCBNames <- function(out, release, unit) {
  getNames(out, dim = 1) <- paste(getNames(out, dim = 1), release)
  getNames(out, dim = 2) <- paste0(getNames(out, dim = 2), " (", unit, ")")
  out <- addDim(out, dim = 3.1, dimName = "scenario", item = "historical")
  names(dimnames(out))[3] <- "scenario.model.variable"
  return(out)
}
