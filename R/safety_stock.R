#' Simulation-Based Safety Stock Calculation
#'
#' Determines buffer inventory to hold so that the probability of stockout
#' before the next replenishment is below the target service level. Replaces
#' the standard normal-distribution formula with a Monte Carlo simulation that
#' correctly handles skewed demand, variable lead times, and the compounding
#' of both sources of uncertainty.
#'
#' @param demand_history A data frame with columns \code{week} (Date) and
#'   \code{quantity} (integer). Minimum 30 observations recommended.
#' @param lead_time Numeric. Average lead time in weeks. Used as the mean of
#'   the lead time distribution. Required unless \code{lead_time_history} is
#'   supplied.
#' @param lead_time_sd Numeric. Standard deviation of lead time in weeks.
#'   Default 0.5. Only used when \code{lead_time_history} is not supplied.
#' @param lead_time_history Optional data frame with column \code{lead_time_weeks}
#'   (numeric). If supplied with >= 30 rows, overrides \code{lead_time} and
#'   \code{lead_time_sd} and bootstraps lead times empirically.
#' @param service_level Numeric in (0,1). Target probability of not stocking
#'   out. Default 0.95.
#' @param n_sim Integer. Number of Monte Carlo simulation runs. Default 10000.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{safety_stock_simulation}{Safety stock from simulation (units)}
#'     \item{safety_stock_formula}{Safety stock from normal-distribution formula}
#'     \item{difference}{Simulation minus formula (positive = formula underestimates)}
#'     \item{pct_difference}{Percentage difference relative to formula}
#'     \item{ci_lower}{Lower bound of 95\% CI on simulation estimate}
#'     \item{ci_upper}{Upper bound of 95\% CI on simulation estimate}
#'     \item{skewness}{Skewness of the weekly demand distribution}
#'     \item{service_level}{The service level used}
#'     \item{sim_distribution}{Full vector of n_sim simulated demand totals}
#'   }
#'
#' @examples
#' data(sku_demand)
#' sku1 <- sku_demand[sku_demand$sku == "SKU_001", ]
#' ss <- safety_stock(sku1, lead_time = 3, lead_time_sd = 0.5, service_level = 0.95)
#' print(ss)
#'
#' @importFrom stats rnorm quantile sd qnorm
#' @export
safety_stock <- function(demand_history,
                         lead_time = NULL,
                         lead_time_sd = 0.5,
                         lead_time_history = NULL,
                         service_level = 0.95,
                         n_sim = 10000L) {
  # --- Input validation ---
  if (!all(c("week", "quantity") %in% names(demand_history))) {
    stop("'demand_history' must have columns 'week' and 'quantity'.")
  }
  if ("sku" %in% names(demand_history) && length(unique(demand_history$sku)) > 1L) {
    stop(
      "'demand_history' contains multiple SKUs. Filter to a single SKU first, e.g.:\n",
      "  safety_stock(sku_demand[sku_demand$sku == \"SKU_001\", ], lead_time = 3)"
    )
  }
  if (service_level <= 0 || service_level >= 1) {
    stop("'service_level' must be strictly between 0 and 1.")
  }
  if (is.null(lead_time) && is.null(lead_time_history)) {
    stop("Supply either 'lead_time' (scalar) or 'lead_time_history' (data frame).")
  }

  demand_vec <- demand_history$quantity
  demand_vec <- demand_vec[!is.na(demand_vec)]
  n_demand <- length(demand_vec)
  if (n_demand < 10) {
    stop("At least 10 demand observations required.")
  }

  # --- Lead time distribution ---
  use_empirical_lt <- !is.null(lead_time_history) &&
    "lead_time_weeks" %in% names(lead_time_history) &&
    nrow(lead_time_history) >= 30

  if (use_empirical_lt) {
    lt_vec <- lead_time_history$lead_time_weeks
    mean_lt <- mean(lt_vec)
    sd_lt <- sd(lt_vec)
  } else {
    if (is.null(lead_time)) {
      stop("'lead_time' is required when 'lead_time_history' is not supplied.")
    }
    mean_lt <- lead_time
    sd_lt <- lead_time_sd
    if (mean_lt <= 0) stop("'lead_time' must be positive.")
  }

  # ================================================================
  # Monte Carlo Simulation
  # Mathematical method: non-parametric bootstrap of demand combined
  # with parametric (or empirical) draw of lead time
  # D_L = sum of L i.i.d. draws from empirical demand distribution
  # where L ~ N(mean_lt, sd_lt^2) truncated at 1
  # ================================================================
  set.seed(123L) # reproducibility
  sim_totals <- numeric(n_sim)

  for (i in seq_len(n_sim)) {
    # Draw lead time
    if (use_empirical_lt) {
      L <- sample(lt_vec, 1, replace = TRUE)
    } else {
      L <- stats::rnorm(1, mean = mean_lt, sd = sd_lt)
    }
    L <- max(1L, round(L))

    # Draw L weekly demands and sum -- total demand during lead time
    d_sample <- sample(demand_vec, size = L, replace = TRUE)
    sim_totals[i] <- sum(d_sample)
  }

  # ================================================================
  # Safety stock: service-level quantile minus mean
  # SS = Q_p(D_L) - mean(D_L)
  # ================================================================
  q_target <- stats::quantile(sim_totals, probs = service_level)
  mean_total <- mean(sim_totals)
  ss_sim <- max(0, q_target - mean_total)

  # Simplified CI using empirical quantile variance
  boot_q <- replicate(200, {
    idx <- sample(n_sim, n_sim, replace = TRUE)
    stats::quantile(sim_totals[idx], probs = service_level) - mean(sim_totals[idx])
  })
  ci_lower <- max(0, stats::quantile(boot_q, 0.025))
  ci_upper <- stats::quantile(boot_q, 0.975)

  # ================================================================
  # Normal-distribution formula (textbook benchmark)
  # Includes BOTH demand variance and lead-time variance:
  # Var(D_L) = L * sigma_d^2 + mu_d^2 * sigma_L^2
  # SS_formula = z_p * sqrt(L * sigma_d^2 + mu_d^2 * sigma_L^2)
  # ================================================================
  mu_d <- mean(demand_vec)
  sigma_d <- stats::sd(demand_vec)
  z_p <- stats::qnorm(service_level)
  ss_formula <- z_p * sqrt(mean_lt * sigma_d^2 + mu_d^2 * sd_lt^2)

  # ================================================================
  # Skewness of weekly demand distribution
  # skewness = E[(X - mu)^3] / sigma^3
  # Positive skewness => formula underestimates safety stock
  # ================================================================
  skewness <- mean((demand_vec - mu_d)^3) / (sigma_d^3)

  difference <- ss_sim - ss_formula
  pct_difference <- if (ss_formula > 0) 100 * difference / ss_formula else NA

  result <- list(
    safety_stock_simulation = round(ss_sim, 0),
    safety_stock_formula    = round(ss_formula, 0),
    difference              = round(difference, 0),
    pct_difference          = round(pct_difference, 1),
    ci_lower                = round(ci_lower, 0),
    ci_upper                = round(ci_upper, 0),
    skewness                = round(skewness, 3),
    service_level           = service_level,
    mean_lead_time          = round(mean_lt, 2),
    sd_lead_time            = round(sd_lt, 2),
    n_sim                   = n_sim,
    sim_distribution        = sim_totals
  )
  class(result) <- "supplystat_safety"
  result
}


#' Print method for supplystat_safety
#' @param x A supplystat_safety object
#' @param ... Additional arguments (ignored)
#' @export
print.supplystat_safety <- function(x, ...) {
  cat(sprintf(
    "Safety Stock Analysis (Service Level: %.0f%%)\n",
    x$service_level * 100
  ))
  cat(sprintf(
    "Lead time: mean = %.1f weeks, SD = %.1f weeks\n",
    x$mean_lead_time, x$sd_lead_time
  ))
  cat("\n")
  cat(sprintf(
    "  Simulation-based safety stock : %d units  (95%% CI: %d to %d)\n",
    x$safety_stock_simulation, x$ci_lower, x$ci_upper
  ))
  cat(sprintf(
    "  Formula-based safety stock    : %d units\n",
    x$safety_stock_formula
  ))
  cat(sprintf(
    "  Difference                    : %+d units (%+.1f%%)\n",
    x$difference, x$pct_difference
  ))
  cat("\n")
  if (x$skewness > 0.5) {
    cat(sprintf("  Demand is right-skewed (skewness = %.2f).\n", x$skewness))
    cat("  Normal distribution assumption underestimates risk.\n")
    cat("  Simulation-based estimate is more reliable.\n")
  } else {
    cat(sprintf("  Demand skewness = %.2f (close to symmetric).\n", x$skewness))
    cat("  Formula and simulation estimates should be similar.\n")
  }
  invisible(x)
}

# ============================================================
# setting up the plots. spent way too long figuring out mfrow tbh
# hopefully the user doesn't resize the window too small lol
# ============================================================
#' Plot a safety stock simulation dashboard
#'
#' Produces a 2x2 panel figure:
#' \enumerate{
#'   \item Density of simulated demand vs Normal approximation
#'   \item Service level curve (CDF)
#'   \item Margin of Safety Tradeoff
#'   \item Risk Scorecard
#' }
#' @param x A supplystat_safety object.
#' @param main Overall figure title.
#' @param ... Additional arguments passed to \code{par()}.
#' @importFrom graphics plot hist lines abline rect text mtext legend polygon
#' @importFrom stats density dnorm ecdf sd
#' @importFrom grDevices adjustcolor
#' @export
plot.supplystat_safety <- function(x, main = "Safety Stock Risk Dashboard", ...) {
  C_BLUE <- "#6B48FF"
  C_GREEN <- "#00C896"
  C_ORANGE <- "#FF5C00"
  C_GREY <- "#8BA3B6"
  C_DARK <- "#2B3440"
  C_BG <- "#FDFDFD"

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)

  graphics::par(
    mfrow = c(2, 2),
    oma = c(2.5, 0.5, 4.5, 0.5),
    mar = c(4.2, 5.2, 3.8, 3.5),
    mgp = c(3.0, 0.7, 0),
    tcl = -0.3,
    family = "sans", bg = C_BG,
    ...
  )

  panel_title <- function(line1, line2 = NULL) {
    graphics::mtext(line1,
      side = 3, line = 2.2,
      cex = 0.80, font = 2, adj = 0, col = C_DARK
    )
    if (!is.null(line2)) {
      graphics::mtext(line2,
        side = 3, line = 0.9,
        cex = 0.68, font = 3, adj = 0, col = C_GREY
      )
    }
  }

  sim_totals <- x$sim_distribution
  ss_sim <- x$safety_stock_simulation
  ss_form <- x$safety_stock_formula
  mean_d <- mean(sim_totals)
  target <- mean_d + ss_sim
  sl <- x$service_level

  # ============================================================
  # Panel 1: Histogram vs Normal
  # ============================================================
  d_sim <- stats::density(sim_totals)

  x_seq <- seq(min(sim_totals) * 0.8, max(sim_totals) * 1.1, length.out = 200)
  y_norm <- stats::dnorm(x_seq, mean = mean(sim_totals), sd = stats::sd(sim_totals))

  graphics::plot(d_sim,
    col = "white", border = NA,
    main = "", xlab = "Demand During Lead Time", ylab = "Probability Density",
    las = 1, xlim = range(x_seq), ylim = c(0, max(d_sim$y, y_norm) * 1.1)
  )

  graphics::polygon(c(min(d_sim$x), d_sim$x, max(d_sim$x)), c(0, d_sim$y, 0), col = adjustcolor(C_BLUE, 0.15), border = NA)

  # Shade the tail exceeding safety stock
  idx_tail <- which(d_sim$x > target)
  if (length(idx_tail) > 0) {
    graphics::polygon(c(target, d_sim$x[idx_tail], max(d_sim$x)),
      c(0, d_sim$y[idx_tail], 0),
      col = adjustcolor(C_ORANGE, 0.4), border = NA
    )
  }

  graphics::lines(d_sim$x, d_sim$y, col = C_BLUE, lwd = 2.5)
  graphics::lines(x_seq, y_norm, col = C_GREY, lwd = 2, lty = 2)

  graphics::abline(v = mean_d, col = C_DARK, lwd = 2, lty = 1)
  graphics::abline(v = target, col = C_ORANGE, lwd = 2.5, lty = 1)

  graphics::legend("topright",
    legend = c("Simulated Demand", "Normal Approx.", "Safety Stock Limit"),
    col = c(C_BLUE, C_GREY, C_ORANGE), lwd = c(2.5, 2, 2.5), lty = c(1, 2, 1),
    bty = "n", cex = 0.7
  )

  panel_title("DEMAND DISTRIBUTION OVER LEAD TIME", paste("Target:", round(sl * 100, 1), "% Service Level"))

  # ============================================================
  # Panel 2: Risk Profile (CDF)
  # ============================================================
  ecdf_sim <- stats::ecdf(sim_totals)
  y_cdf <- ecdf_sim(x_seq)
  y_cdf_norm <- stats::pnorm(x_seq, mean = mean(sim_totals), sd = stats::sd(sim_totals))

  graphics::plot(x_seq, y_cdf,
    type = "l", col = C_BLUE, lwd = 2.5,
    main = "", xlab = "Inventory Level (Mean Demand + Safety Stock)", ylab = "Probability of NOT Stocking Out",
    las = 1, ylim = c(0, 1.05)
  )
  graphics::lines(x_seq, y_cdf_norm, col = C_GREY, lwd = 2, lty = 2)

  # Highlight Target interception
  graphics::abline(h = sl, col = C_GREEN, lwd = 1.5, lty = 2)
  graphics::abline(v = target, col = C_ORANGE, lwd = 1.5, lty = 2)
  graphics::points(target, sl, pch = 21, bg = C_ORANGE, col = "white", cex = 1.5)

  # Box for safety stock width
  graphics::rect(mean_d, 0, target, sl, col = adjustcolor(C_GREEN, 0.1), border = adjustcolor(C_GREEN, 0.5), lty = 3)
  graphics::text((mean_d + target) / 2, sl / 2, "Safety\nStock", col = C_DARK, font = 2, cex = 0.8)

  panel_title("INVENTORY RISK CURVE", "Higher inventory exponentially increases service level")

  # ============================================================
  # Panel 3: Margin of Error Tradeoff (Sim vs Formula)
  # ============================================================
  graphics::plot(NA,
    xlim = c(0, 100), ylim = c(0, 3),
    axes = FALSE, xlab = "", ylab = "", main = ""
  )

  max_s <- max(ss_sim, ss_form, 1)

  graphics::rect(10, 1.8, 10 + (ss_sim / max_s) * 80, 2.4, col = C_BLUE, border = NA)
  graphics::rect(10, 0.8, 10 + (ss_form / max_s) * 80, 1.4, col = C_GREY, border = NA)

  graphics::text(10, 2.6, "Simulation (Accurate Tail Risk)", adj = 0, font = 2, col = C_DARK, cex = 0.9)
  graphics::text(10 + (ss_sim / max_s) * 80 + 2, 2.1, paste(ss_sim, "units"), adj = 0, font = 2, col = C_BLUE)

  graphics::text(10, 1.6, "Textbook Formula (Normal Approx.)", adj = 0, font = 2, col = C_DARK, cex = 0.9)
  graphics::text(10 + (ss_form / max_s) * 80 + 2, 1.1, paste(ss_form, "units"), adj = 0, font = 2, col = C_GREY)

  diff_p <- x$difference
  pct_p <- if (is.na(x$pct_difference)) 0 else abs(x$pct_difference)
  diff_col <- if (diff_p > 0) C_ORANGE else if (diff_p < 0) C_GREEN else C_DARK
  graphics::text(10, 0.3, sprintf(
    "Simulation is %s %d units (%.1f%%) vs formula.",
    ifelse(diff_p > 0, "adding", "subtracting"), abs(diff_p), pct_p
  ),
  adj = 0, font = 3, col = diff_col, cex = 1
  )

  panel_title("SIMULATION VS TEXTBOOK", "Because demand is skewed, textbook formulas underestimate risk")

  # ============================================================
  # Panel 4: Scorecard
  # ============================================================
  graphics::plot.new()
  graphics::plot.window(xlim = c(0, 1), ylim = c(0, 10))
  graphics::rect(0, 0, 1, 10, col = C_BG, border = "#B0C4D8", lwd = 1.5)
  graphics::rect(0, 8.8, 1, 10, col = C_BLUE, border = NA)
  graphics::text(0.5, 9.4, "SAFETY STOCK SCORECARD", cex = 0.90, font = 2, col = "white", adj = c(0.5, 0.5))

  rows <- list(
    list(l = "Target Service Level", v = sprintf("%.1f%%", sl * 100), c = C_GREEN),
    list(l = "Mean Lead Time", v = sprintf("%.2f wks", x$mean_lead_time), c = C_DARK),
    list(l = "Safety Stock (Sim)", v = sprintf("%d units", ss_sim), c = C_BLUE),
    list(l = "95% Confidence Band", v = sprintf("[%d, %d]", x$ci_lower, x$ci_upper), c = C_GREY),
    list(l = "Demand Skewness", v = sprintf("%.2f", x$skewness), c = if (x$skewness > 0.5) C_ORANGE else C_DARK)
  )

  y_top <- 8.0
  y_step <- 1.4
  for (i in seq_along(rows)) {
    r <- rows[[i]]
    yy <- y_top - (i - 1) * y_step
    if (i %% 2 == 0) graphics::rect(0.01, yy - 0.5, 0.99, yy + 0.5, col = adjustcolor("white", 0.55), border = NA)
    graphics::text(0.05, yy, r$l, adj = c(0, 0.5), cex = 0.8, col = C_GREY, font = 1)
    graphics::text(0.95, yy, r$v, adj = c(1, 0.5), cex = 0.8, col = r$c, font = 2)
  }

  graphics::rect(0.01, 0.08, 0.99, 1.4, col = adjustcolor(C_GREEN, 0.1), border = adjustcolor(C_GREEN, 0.5), lwd = 1.2)
  graphics::text(0.5, 0.74, sprintf("Hold %d baseline units + %d safety units", round(mean_d), ss_sim),
    adj = c(0.5, 0.5), cex = 0.7, col = C_GREEN, font = 2
  )

  # ============================================================
  # Outer master title
  # ============================================================
  graphics::mtext(main, outer = TRUE, side = 3, line = 3.0, cex = 1.18, font = 2, col = C_DARK)
  graphics::mtext(paste0("Monte Carlo Bootstrap Simulation (n=", x$n_sim, ")"),
    outer = TRUE, side = 3, line = 1.5, cex = 0.70, font = 3, col = C_GREY
  )

  invisible(x)
}
