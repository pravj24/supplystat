## Script to generate the sku_demand built-in dataset
## Run this once to create data/sku_demand.rda

set.seed(42)

generate_sku <- function(sku_id, n_weeks = 208,
                         base_demand, trend, seasonality_amp,
                         cv, intermittent = FALSE) {
  weeks <- seq(as.Date("2021-01-04"), by = "week", length.out = n_weeks)

  # Trend component: linear
  trend_component <- base_demand + trend * seq_len(n_weeks)

  # Seasonal component: annual cycle (52-week period)
  seasonal_component <- seasonality_amp * sin(2 * pi * seq_len(n_weeks) / 52)

  # Noise: proportional to base demand (multiplicative noise via CV)
  noise <- rnorm(n_weeks, mean = 0, sd = cv * base_demand)

  demand <- trend_component + seasonal_component + noise
  demand <- pmax(round(demand), 0)

  # Intermittent: zero out ~40% of weeks
  if (intermittent) {
    zero_idx <- sample(n_weeks, size = floor(0.4 * n_weeks))
    demand[zero_idx] <- 0L
  }

  data.frame(
    sku      = sku_id,
    week     = weeks,
    quantity = as.integer(demand),
    stringsAsFactors = FALSE
  )
}

# --- Cluster 1: high volume, stable, low seasonality (12 SKUs) ---
cluster1 <- lapply(1:12, function(i) {
  generate_sku(
    sprintf("SKU_%03d", i),
    base_demand     = sample(250:500, 1),
    trend           = runif(1, -0.1, 0.1),
    seasonality_amp = sample(5:15, 1),
    cv              = runif(1, 0.05, 0.12)
  )
})

# --- Cluster 2: high volume, strong seasonality (13 SKUs) ---
cluster2 <- lapply(13:25, function(i) {
  generate_sku(
    sprintf("SKU_%03d", i),
    base_demand     = sample(150:400, 1),
    trend           = runif(1, 0, 0.3),
    seasonality_amp = sample(60:120, 1),
    cv              = runif(1, 0.08, 0.18)
  )
})

# --- Cluster 3: low volume, intermittent (15 SKUs) ---
cluster3 <- lapply(26:40, function(i) {
  generate_sku(
    sprintf("SKU_%03d", i),
    base_demand     = sample(20:80, 1),
    trend           = runif(1, -0.05, 0.05),
    seasonality_amp = sample(2:10, 1),
    cv              = runif(1, 0.25, 0.55),
    intermittent    = TRUE
  )
})

# --- Cluster 4: declining trend (10 SKUs) ---
cluster4 <- lapply(41:50, function(i) {
  generate_sku(
    sprintf("SKU_%03d", i),
    base_demand     = sample(100:250, 1),
    trend           = runif(1, -0.5, -0.15),
    seasonality_amp = sample(10:30, 1),
    cv              = runif(1, 0.10, 0.20)
  )
})

sku_demand <- do.call(rbind, c(cluster1, cluster2, cluster3, cluster4))
rownames(sku_demand) <- NULL

save(sku_demand, file = "data/sku_demand.rda", compress = "xz")
cat("sku_demand saved:", nrow(sku_demand), "rows,",
    length(unique(sku_demand$sku)), "SKUs\n")
