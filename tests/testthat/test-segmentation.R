library(testthat)
library(supplystat)


test_that("segmentation produces cluster assignments", {
  
  data(sku_demand)
  
  seg <- segment_skus(sku_demand)
  
  expect_true(
    "cluster" %in% names(seg$assignments)
  )
  
  expect_equal(
    nrow(seg$assignments),
    length(unique(seg$assignments$sku))
  )
  
})
