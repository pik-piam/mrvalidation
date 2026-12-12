#' @title readGCB2025
#' @description Reads land-use change CO2 emissions of the bookkeeping models BLUE, OSCAR and LUCE from the
#' Global Carbon Budget 2025.
#' @param subtype "global" (net emissions per model and GCB's peat drainage and peat fire term, GtC per year) or
#' "national" (net emissions per model and country, MtC per year)
#' @return magpie object
#' @author Florian Humpenoeder
#' @seealso \code{\link{downloadGCB2025}}, \code{\link{calcValidGCB2025}}
#' @examples
#' \dontrun{
#' readSource("GCB2025", subtype = "national")
#' }
readGCB2025 <- function(subtype = "global") {
  models <- c("BLUE", "OSCAR", "LUCE")
  if (subtype == "global") {
    sheet <- as.data.frame(readxl::read_excel("Global_Carbon_Budget_2025_v1.0.xlsx",
                                              sheet = "Land-Use Change Emissions",
                                              col_names = FALSE, .name_repair = "minimal"))
    headerRow <- which(sheet[[1]] == "Year")
    blockNames <- as.character(unlist(sheet[headerRow, ]))
    labels <- tolower(as.character(unlist(sheet[headerRow + 1, ])))
    rows <- (headerRow + 2):nrow(sheet)
    rows <- rows[!is.na(suppressWarnings(as.integer(sheet[rows, 1])))]
    blockStarts <- which(!is.na(blockNames))
    # the column of a component (sub-label) within a model block
    component <- function(block, label) {
      start <- which(blockNames == block)
      end <- min(c(blockStarts[blockStarts > start], ncol(sheet) + 1)) - 1
      hit <- start - 1 + which(startsWith(labels[start:end], label))
      stopifnot(length(hit) == 1)
      as.numeric(sheet[rows, hit])
    }
    values <- cbind(vapply(models, component, numeric(length(rows)), label = "net"),
                    peat = component("GCB", "peat drainage"))
    out <- new.magpie("GLO", paste0("y", as.integer(sheet[rows, 1])), colnames(values), values)
  } else if (subtype == "national") {
    file <- "National_LandUseChange_Carbon_Emissions_2025_v1.0.xlsx"
    out <- NULL
    for (model in models) {
      sheet <- as.data.frame(readxl::read_excel(file, sheet = model, col_names = FALSE, .name_repair = "minimal"))
      headerRow <- which(startsWith(as.character(sheet[[1]]), "unit"))
      countries <- as.character(unlist(sheet[headerRow, -1]))
      rows <- (headerRow + 1):nrow(sheet)
      rows <- rows[!is.na(suppressWarnings(as.integer(sheet[rows, 1])))]
      # columns "Global", "EU27", "OTHER" and "DISPUTED" are no countries and are dropped
      iso <- toolCountry2isocode(countries, warn = FALSE,
                                 mapping = c("State of Palestine" = "PSE", "Vatican City" = "VAT"))
      keep <- !is.na(iso)
      values <- vapply(which(keep) + 1, function(col) as.numeric(sheet[rows, col]), numeric(length(rows)))
      x <- new.magpie(iso[keep], paste0("y", as.integer(sheet[rows, 1])), model, t(values))
      out <- mbind(out, x)
    }
  } else {
    stop("unknown subtype ", subtype)
  }
  return(out)
}
