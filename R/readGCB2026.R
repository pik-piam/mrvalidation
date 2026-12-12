#' @title readGCB2026
#' @description Reads land-use change CO2 emissions of the bookkeeping models BLUE, OSCAR and LUCE from the Global
#' Carbon Budget 2026: net; clearing of forest and of other vegetation for permanent land use (without shifting
#' cultivation); conversion among cropland, pasture and urban land; and the peat drainage and peat fire term (mean of
#' FAO, LPX-Bern and ORCHIDEE-PEAT), contained in each model's net.
#' @param subtype "global" (PgC per year) or "national" (TgC per year, by country)
#' @return magpie object with the items model.component (models BLUE, OSCAR, LUCE; components net, forestPermanent,
#' nonforestPermanent, conversion) and mean.peat
#' @author Florian Humpenoeder
#' @seealso \code{\link{downloadGCB2026}}, \code{\link{calcValidGCB2026}}
#' @examples
#' \dontrun{
#' readSource("GCB2026", subtype = "national")
#' }
readGCB2026 <- function(subtype = "global") {
  models <- c("BLUE", "OSCAR", "LUCE")
  components <- c(net = "01-net-eluc", forestPermanent = "07-clearing-forest-permanent",
                  nonforestPermanent = "09-clearing-nonforest-permanent", conversion = "05-cropland-pasture-urban",
                  peat = "06-peat-emissions")
  if (subtype == "global") {
    file <- "GCB2026_ELUC_global_1850-2025.xlsx"
    readSheet <- function(component, column) {
      sheet <- as.data.frame(readxl::read_excel(file, sheet = sub("^[0-9]+-", "", components[[component]])))
      sheet <- sheet[!is.na(suppressWarnings(as.integer(sheet[[1]]))), , drop = FALSE]
      return(new.magpie("GLO", paste0("y", as.integer(sheet[[1]])), paste(column, component, sep = "."),
                        as.numeric(sheet[[column]])))
    }
  } else if (subtype == "national") {
    readSheet <- function(component, column) {
      file <- paste0("GCB2026_ELUC_country-level_", components[[component]], "_1850-2025.xlsx")
      sheet <- as.data.frame(readxl::read_excel(file, sheet = column))
      sheet <- sheet[!is.na(suppressWarnings(as.integer(sheet[[1]]))), , drop = FALSE]
      # columns "OTHER" and "DISPUTED" are no countries and are dropped
      countries <- intersect(names(sheet)[-1], as.character(getISOlist()))
      x <- new.magpie(countries, paste0("y", as.integer(sheet[[1]])), paste(column, component, sep = "."),
                      t(as.matrix(sheet[, countries])))
      # same country list in every sheet, as mbind needs
      return(toolCountryFill(x, fill = NA, verbosity = 2))
    }
  } else {
    stop("unknown subtype ", subtype)
  }
  out <- NULL
  for (component in setdiff(names(components), "peat")) {
    for (model in models) {
      out <- mbind(out, readSheet(component, model))
    }
  }
  peat <- readSheet("peat", "multi-model-mean")
  getNames(peat) <- "mean.peat"
  out <- mbind(out, peat)
  getSets(out)[3:4] <- c("model", "component")
  return(out)
}
