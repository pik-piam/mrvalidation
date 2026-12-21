#' @title calcValidAEI
#'
#' @description Returns historical area equipped for irrigation.
#'
#' @param datasource Currently available: \code{"LUH3"} (cropland irrigated at least once in the last
#'                   20 years), \code{"HID"}, \code{"GMIA"}, \code{"Mehta2024_Siebert2013"} and
#'                   \code{"Mehta2024_Meier2018"}
#' @return list of magpie object with data and weight
#' @author Stephen Wirth, Anne Biewald, Felicitas Beier
#' @importFrom magpiesets reportingnames
#' @importFrom magclass collapseNames mbind setYears getItems time_interpolate dimSums
#' @importFrom madrat calcOutput readSource toolCountryFill

calcValidAEI <- function(datasource = "LUH3") {

  selectyears <- magpiesets::findset("past_til2020", noset = "original")
  years       <- as.integer(substring(selectyears, 2))

  if (datasource == "LUH3") {
    # calcLUH3 materialises the LUH3 raster in long format, so its peak memory
    # scales with the number of years requested per call. Load in chunks and
    # reduce each one to irrigated area per cell before the next one is read.
    yearsNeeded <- (years[1] - 20):utils::tail(years, 1)
    chunks <- split(yearsNeeded, ceiling(seq_along(yearsNeeded) / 20))
    luh <- mbind(lapply(chunks, function(yrs) {
      collapseNames(calcOutput("LUH3", landuseTypes = "magpie", irrigation = TRUE,
                               cellular = TRUE, yrs = yrs, aggregate = FALSE)[, , "irrigated"])
    }))
    # Cropland that is irrigated at least once in the last 20 years
    # is defined as "equipped for irrigation".
    out <- mbind(lapply(years, function(year) {
      span <- paste0("y", (year - 20):year)
      setYears(Reduce(pmax, lapply(span, function(y) luh[, y, ])), paste0("y", year))
    }))
    out <- toolCountryFill(dimSums(out, dim = c(1.1, 1.2)), fill = 0)
  } else if (datasource %in% c("Mehta2024_Siebert2013", "Mehta2024_Meier2018")) {
    subtype <- c(Mehta2024_Siebert2013 = "v4_GMIA", Mehta2024_Meier2018 = "v4_Meier2018")[[datasource]]
    out <- readSource("Mehta2024", subtype = subtype, convert = "onlycorrect")
    out <- time_interpolate(out, interpolated_year = selectyears)
    # remove negative values introduced by time interpolation
    out <- pmax(out, 0)
    out <- dimSums(out[, intersect(getItems(out, dim = 2), selectyears), ], dim = c("x", "y"))
    out <- toolCountryFill(out, fill = 0)
  } else if (datasource == "HID") {
    out <- readSource("HID", "national_1900_2005") / 10^6
  } else if (datasource == "GMIA") {
    out <- calcOutput("GMIA", aggregate = FALSE)[, , "AEI_ha_"] / 10^6
  } else {
    stop("Given datasource currently not supported!")
  }

  out <- collapseDim(out, dim = 3)
  out <- add_dimension(out, dim = 3.1, add = "scenario", nm = "historical")
  out <- add_dimension(out, dim = 3.2, add = "model", nm = datasource)
  out <- add_dimension(out, dim = 3.3, add = "variable",
                       nm = "Resources|Land Cover|Cropland|Area equipped for irrigation (million ha)")

  return(list(x = out,
              weight = NULL,
              unit = "million ha",
              min = 0,
              description = "Area equipped for Irrigation in Mha"))
}
