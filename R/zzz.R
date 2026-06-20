# Package startup message

.onAttach <- function(libname, pkgname) {
  packageStartupMessage(
    "supplystat v1.0.1 loaded.\n",
    "Built-in dataset: sku_demand (50 SKUs, 208 weeks)\n",
    "Functions: demand_forecast(), safety_stock(), segment_skus(), cv_forecast_evaluate()"
  )
}
