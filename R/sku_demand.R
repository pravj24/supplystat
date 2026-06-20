#' Weekly Demand History for 50 Simulated SKUs
#'
#' A built-in dataset containing 208 weeks (4 years, 2021-01-04 to 2024-12-30)
#' of weekly demand observations for 50 simulated products spanning four
#' distinct demand archetypes. Every function in the package works immediately
#' on this dataset without any additional data required.
#'
#' @format A data frame with 10,400 rows and 3 columns:
#' \describe{
#'   \item{sku}{Character. Product identifier (SKU_001 to SKU_050).}
#'   \item{week}{Date. Week start date (Mondays).}
#'   \item{quantity}{Integer. Units sold in that week. Zero values represent
#'     weeks with no demand (intermittent SKUs).}
#' }
#'
#' @details
#' The 50 SKUs are drawn from four demand archetypes:
#' \describe{
#'   \item{SKU_001 to SKU_012}{High volume, stable, low seasonality.
#'     Base demand 250-500 units/week, CV 0.05-0.12, seasonal amplitude 5-15 units.}
#'   \item{SKU_013 to SKU_025}{High volume, strong seasonality.
#'     Base demand 150-400 units/week, seasonal amplitude 60-120 units.}
#'   \item{SKU_026 to SKU_040}{Low volume, intermittent.
#'     Base demand 20-80 units/week, 40\% zero weeks, high CV 0.25-0.55.}
#'   \item{SKU_041 to SKU_050}{Declining trend.
#'     Base demand 100-250 units/week, negative trend -0.5 to -0.15 units/week.}
#' }
#'
#' Each SKU's demand is generated using a base signal plus Gaussian noise,
#' strictly floored at zero and rounded to integer values to simulate real sales:
#' \deqn{y_t = \max\left(0, \lfloor \mu + \beta t + A \sin(2\pi t / 52) + \varepsilon_t \rceil\right)}
#' where \eqn{\mu} is the base demand, \eqn{\beta} is the trend slope, \eqn{A} is the seasonal
#' amplitude, and the error term is \eqn{\varepsilon_t \sim \mathcal{N}(0, (CV \cdot \mu)^2)}.
#' 
#' For intermittent SKUs (Archetype 3), a zero-inflation Bernoulli mask is 
#' applied to force exact zero-demand weeks.
#'
#' @source Simulated data generated for package illustration. See
#'   \code{data-raw/generate_data.R} for the generation script.
#'
#' @examples
#' data(sku_demand)
#' head(sku_demand)
#' table(sku_demand$sku)[1:5]
#' hist(sku_demand$quantity[sku_demand$sku == "SKU_001"],
#'      main = "SKU_001 weekly demand", xlab = "Units")
"sku_demand"
