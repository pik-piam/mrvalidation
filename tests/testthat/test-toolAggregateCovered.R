test_that("toolAggregateCovered gives NA where countries with a value hold too little of the area", {
  countries <- c("AAA", "BBB", "CCC")
  mapping <- data.frame(country = countries, region = c("ONE", "ONE", "TWO"))
  x <- new.magpie(countries, 2020, "stock", c(100, 200, 50))
  area <- new.magpie(countries, 2020, "stock", c(1, 3, 2))

  # region ONE: BBB without a value, AAA holds a quarter of the area
  weight <- area
  weight["BBB", , ] <- 0
  aggregated <- toolAggregateCovered(x, mapping, weight = weight, to = "region", area = area)
  expect_true(is.na(as.vector(aggregated["ONE", , ])))
  expect_equal(as.vector(aggregated["TWO", , ]), 50)

  # all countries with a value: weighted mean
  aggregated <- toolAggregateCovered(x, mapping, weight = area, to = "region", area = area)
  expect_equal(as.vector(aggregated["ONE", , ]), (100 * 1 + 200 * 3) / 4)

  # coverage exactly at the threshold gives NA
  area["BBB", , ] <- 1
  weight <- area
  weight["BBB", , ] <- 0
  aggregated <- toolAggregateCovered(x, mapping, weight = weight, to = "region", area = area)
  expect_true(is.na(as.vector(aggregated["ONE", , ])))
})
