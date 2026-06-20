#' supplystat: Statistical Demand Forecasting and Inventory Optimization
#'
#' @description
#' \code{supplystat} takes a company's weekly product sales history and returns
#' demand forecasts with probability intervals, simulation-based safety stock
#' levels, k-means demand segmentation, and rolling-origin cross-validation.
#' All functions operate on the built-in \code{\link{sku_demand}} dataset
#' immediately after installation -- no external data, APIs, or databases required.
#'
#' @section Mathematical Methods Summary:
#'
#' The package is built on five statistical techniques from the course syllabus:
#'
#' \strong{1. Gradient Descent / NNLS (demand_forecast)}
#'
#' Ensemble weights (w1, w2, w3) for the three base forecasting models are
#' learned by solving a constrained least-squares problem on a held-out
#' validation window:
#' \deqn{\min_{w \geq 0,\; \mathbf{1}^T w = 1} \|y_{val} - F w\|^2}
#' The algorithm is projected gradient descent on the probability simplex:
#' at each iteration the gradient of MSE is computed, a step is taken, and
#' the result is projected back onto the constraint set by clipping to non-negative
#' values and renormalising. This is mathematically equivalent to NNLS
#' (Non-Negative Least Squares) with a sum-to-one constraint.
#'
#' \strong{2. Bootstrap / Sampling (demand_forecast, safety_stock)}
#'
#' Prediction intervals use non-parametric bootstrap resampling of in-sample
#' residuals. For B=2000 bootstrap samples, residuals are drawn with replacement
#' and added to the point forecast path. The empirical quantiles of the 2000 paths
#' form the prediction intervals -- making no assumption about the distribution
#' of forecast errors.
#'
#' \strong{3. Monte Carlo Simulation + CLT (safety_stock)}
#'
#' Safety stock is computed via 10,000 simulation draws of (lead time, demand
#' sequence) pairs from their empirical distributions. The CLT underpins the
#' comparison benchmark: the variance of total demand during lead time is
#' Var(D_L) = L * sigma_d^2 + mu_d^2 * sigma_L^2, accounting for both demand
#' variability and lead-time variability. The formula-based safety stock is
#' SS = z_p * sqrt(L * sigma_d^2 + mu_d^2 * sigma_L^2).
#' The CLT also guarantees the bootstrap mean converges to Gaussian as B grows.
#'
#' \strong{4. k-means Clustering (segment_skus)}
#'
#' Lloyd's algorithm minimises the total within-cluster sum of squares over the
#' standardised 6-dimensional feature matrix. The optimal number of clusters is
#' selected by the elbow method: the second finite difference of WCSS(k) is
#' maximised, identifying the k where marginal gain from adding another cluster
#' drops most sharply. Features are standardised to zero mean and unit variance
#' before clustering to prevent scale dominance.
#'
#' \strong{5. Time-Series Cross-Validation (cv_forecast_evaluate)}
#'
#' Rolling-origin CV with n_folds folds, each with a strictly expanding training
#' window and strictly future test window. MAE is an unbiased estimator of
#' expected absolute error. Interval coverage (proportion of actuals inside the
#' stated 80% band) estimates calibration. By the CLT, the coverage proportion
#' is approximately normal, enabling standard error calculation and calibration
#' verdicts.
#'
#' @section Functions:
#' \describe{
#'   \item{\code{\link{demand_forecast}}}{Ensemble forecast with bootstrap intervals}
#'   \item{\code{\link{safety_stock}}}{Simulation-based safety stock}
#'   \item{\code{\link{segment_skus}}}{k-means demand segmentation}
#'   \item{\code{\link{cv_forecast_evaluate}}}{Rolling-origin cross-validation}
#' }
#'
#' @section Workflow:
#' \preformatted{
#' library(supplystat)
#'
#' # Segment all 50 SKUs into demand archetypes
#' seg <- segment_skus(sku_demand)
#'
#' # Evaluate forecast accuracy on one SKU before committing
#' sku1 <- sku_demand[sku_demand$sku == "SKU_001", ]
#' ev   <- cv_forecast_evaluate(sku1, n_folds = 5)
#' print(ev)
#'
#' # Generate calibrated 12-week forecast
#' fc   <- demand_forecast(sku1, horizon = 12)
#'
#' # Compute safety stock
#' ss   <- safety_stock(sku1, lead_time = 3, lead_time_sd = 0.5)
#' }
#'
#' @keywords internal
"_PACKAGE"
