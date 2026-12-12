#' @title calcValidGCB2025
#' @description Land-use change CO2 emissions of the bookkeeping models BLUE, OSCAR and LUCE from the Global Carbon
#' Budget 2025: World net and net without GCB's peat drainage and peat fire term from the global workbook, regional
#' net from the national data.
#' @param datasource "global" (use with \code{aggregate = FALSE}) or "national" (use with
#' \code{aggregate = "region"})
#' @return List of magpie objects with results on global or country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @seealso \code{\link{readGCB2025}}
#' @examples
#' \dontrun{
#' calcOutput("ValidGCB2025", datasource = "national", aggregate = "region")
#' }
calcValidGCB2025 <- function(datasource = "global") {
  netVar <- "Emissions|CO2|Land|+|Land-use Change"
  exclVar <- "Emissions|CO2|Land|Land-use Change|Excl Peatland"
  if (datasource == "global") {
    x <- readSource("GCB2025", subtype = "global", convert = FALSE) * 44 / 12 * 1000
    net <- x[, , "peat", invert = TRUE]
    excl <- net - collapseDim(x[, , "peat"], dim = 3)
    out <- mbind(addDim(net, dim = 3.2, dimName = "variable", item = netVar),
                 addDim(excl, dim = 3.2, dimName = "variable", item = exclVar))
  } else if (datasource == "national") {
    x <- readSource("GCB2025", subtype = "national") * 44 / 12
    out <- addDim(x, dim = 3.2, dimName = "variable", item = netVar)
  } else {
    stop("unknown datasource ", datasource)
  }
  out <- toolValidGCBNames(out, release = "GCB2025", unit = "Mt CO2/yr")

  return(list(x           = out,
              weight      = NULL,
              unit        = "Mt CO2/yr",
              description = paste("Land-use change CO2 emissions of BLUE, OSCAR and LUCE, Global Carbon Budget 2025;",
                                  "World also without peat drainage and peat fires"),
              isocountries = datasource == "national"))
}
