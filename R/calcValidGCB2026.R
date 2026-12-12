#' @title calcValidGCB2026
#' @description Land-use change CO2 emissions of the bookkeeping models BLUE, OSCAR and LUCE from the Global Carbon
#' Budget 2026, for World or by country: net, net without peat drainage and peat fires, the peat term, permanent land
#' conversion (clearing of forest and other vegetation for permanent land use, and conversion among cropland, pasture
#' and urban land), and the rest of net: wood harvest and forest management, regrowth, and shifting cultivation.
#' @param datasource "global" (use with \code{aggregate = FALSE}) or "national" (use with
#' \code{aggregate = "region"})
#' @param cumulative TRUE: net and net without peat summed over the years after 1995 (Gt CO2)
#' @return List of magpie objects with results on global or country level, weight, unit and description.
#' @author Florian Humpenoeder
#' @seealso \code{\link{readGCB2026}}
#' @examples
#' \dontrun{
#' calcOutput("ValidGCB2026", datasource = "national", aggregate = "region")
#' }
calcValidGCB2026 <- function(datasource = "global", cumulative = FALSE) {
  if (datasource == "global") {
    x <- readSource("GCB2026", subtype = "global", convert = FALSE) * 44 / 12 * 1000
  } else if (datasource == "national") {
    x <- readSource("GCB2026", subtype = "national") * 44 / 12
  } else {
    stop("unknown datasource ", datasource)
  }
  component <- function(name) collapseDim(x[, , name], dim = 3.2)
  net <- component("net")
  # the peat term is one series for all models
  peatPerModel <- net * 0 + collapseDim(x[, , "mean.peat"], dim = 3)
  variables <- list("Emissions|CO2|Land|+|Land-use Change" = net,
                    "Emissions|CO2|Land|Land-use Change|Excl Peatland" = net - peatPerModel)
  if (!cumulative) {
    permanent <- component("forestPermanent") + component("nonforestPermanent") + component("conversion")
    variables <- c(variables,
                   list("Emissions|CO2|Land|Land-use Change|+|Peatland" = peatPerModel,
                        "Emissions|CO2|Land|Land-use Change|Permanent land conversion" = permanent,
                        "Emissions|CO2|Land|Land-use Change|Harvest, regrowth and shifting cultivation" =
                          net - peatPerModel - permanent))
  }
  out <- mbind(lapply(names(variables), function(name) {
    return(addDim(variables[[name]], dim = 3.2, dimName = "variable", item = name))
  }))
  unit <- "Mt CO2/yr"
  if (cumulative) {
    startYear <- 1995
    out <- out[, getYears(out, as.integer = TRUE) >= startYear, ]
    out[, startYear, ] <- 0
    out <- as.magpie(apply(out, c(1, 3), cumsum)) / 1000
    getNames(out, dim = 2) <- sub("Emissions|CO2|Land|", "Emissions|CO2|Land|Cumulative|", getNames(out, dim = 2),
                                  fixed = TRUE)
    unit <- "Gt CO2"
  }
  out <- toolValidGCBNames(out, release = "GCB2026", unit = unit)

  return(list(x           = out,
              weight      = NULL,
              unit        = unit,
              description = paste("Land-use change CO2 emissions of BLUE, OSCAR and LUCE, Global Carbon Budget 2026:",
                                  "net, without and from peat, permanent land conversion, and the rest"),
              isocountries = datasource == "national"))
}
