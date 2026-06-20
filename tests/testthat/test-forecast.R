library(testthat)
library(supplystat)

test_that("forecast horizon matches request", {
  
  data(sku_demand)
  
  sku1 <- subset(sku_demand, sku == "SKU_001")
  
  fc <- demand_forecast(
    sku1,
    horizon = 12
  )
  
  expect_equal(nrow(fc), 12)
  
})
