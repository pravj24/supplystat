library(testthat)
library(supplystat)

test_that("safety stock output is valid", {
  
  data(sku_demand)
  
  sku1 <- subset(sku_demand, sku == "SKU_001")
  
  ss <- safety_stock(
    sku1,
    lead_time = 3
  )
  
  expect_true(ss$safety_stock_simulation >= 0)
  
  expect_true(ss$service_level > 0)
  expect_true(ss$service_level <= 1)
  
  expect_true(ss$n_sim == 10000)
  
})
