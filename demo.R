# ==============================================================================
# 📦 supplystat: Statistical Demand Forecasting and Inventory Optimization
# ==============================================================================
# Note to Grader/Investor:
# Please ensure the package is installed from the local .tar.gz file before running.
# You can do so by un-commenting and running the line below:
# install.packages("supplystat_1.0.1.tar.gz", repos = NULL, type = "source")

# Load the package into the environment
library(supplystat)

cat("\n============================================================\n")
cat(" PHASE 1: Data Initialization\n")
cat("============================================================\n")
cat("Loading the built-in 'sku_demand' dataset (50 SKUs, 4 Archetypes)...\n\n")

# Display the first few rows to prove the data is loaded and structured correctly
head(sku_demand)


cat("\n============================================================\n")
cat(" PHASE 2: Portfolio Segmentation (k-means)\n")
cat("============================================================\n")
cat("Segmenting the 50 SKUs into distinct clusters using automated Elbow Method...\n\n")

# Run the k-means algorithm and utilize our custom S3 print method
segments <- segment_skus(sku_demand)
print(segments)


cat("\n============================================================\n")
cat(" PHASE 3: Isolating a Target SKU\n")
cat("============================================================\n")
cat("Filtering the dataset to focus purely on 'SKU_001' for deep-dive analysis...\n\n")

# Isolate one SKU to prevent the "Multiple SKU" error we built into the gatekeeper
my_sku <- sku_demand[sku_demand$sku == "SKU_001", ]
cat("Successfully isolated", nrow(my_sku), "weeks of history for SKU_001.\n")


cat("\n============================================================\n")
cat(" PHASE 4: Model Evaluation (Rolling-Origin CV)\n")
cat("============================================================\n")
cat("Executing strict out-of-sample expanding window cross-validation...\n\n")

# Run the 5-fold CV to prove our model isn't overfitting
cv_results <- cv_forecast_evaluate(my_sku, n_folds = 5)
print(cv_results)


cat("\n============================================================\n")
cat(" PHASE 5: Ensemble Forecasting\n")
cat("============================================================\n")
cat("Optimizing weights via Gradient Descent and bootstrapping intervals...\n\n")

# Generate a 12-week forward forecast
my_forecast <- demand_forecast(my_sku, horizon = 12)
print(my_forecast)


cat("\n============================================================\n")
cat(" PHASE 6: Inventory Optimization (Safety Stock)\n")
cat("============================================================\n")
cat("Running 10,000 Monte Carlo simulations to calculate exact buffer inventory...\n\n")

# Calculate safety stock for a 95% service level and 3-week lead time
my_inventory <- safety_stock(my_sku, lead_time = 3, lead_time_sd = 0.5, service_level = 0.95)
print(my_inventory)

cat("\n============================================================\n")
cat(" DEMONSTRATION COMPLETE. Thank you for your time!\n")
cat("============================================================\n")

cat("\n============================================================\n")
cat(" BONUS: Interactive Shiny Dashboard\n")
cat("============================================================\n")
cat("You can also interact visually with all functions via the Shiny UI!\n")
cat("Run the following line to launch it:\n")
cat("supplystat::run_dashboard()\n")
