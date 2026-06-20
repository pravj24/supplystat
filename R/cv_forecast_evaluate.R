#' Rolling-Origin Cross-Validation for Forecast Evaluation
#'
#' Evaluates ensemble forecast accuracy and prediction interval calibration
#' using a rolling-origin design. Each fold trains on strictly past data and
#' tests on a strictly future holdout window. Reports per-fold MAE and 80\%
#' interval coverage, plus an overall summary accessible via \code{$metrics}.
#'
#' @param demand_history Data frame with columns \code{week} (Date) and
#'   \code{quantity} (integer). Minimum 104 weeks required.
#' @param n_folds Integer between 2 and 10. Default 5.
#' @param min_train_frac Numeric in (0,1). Minimum training fraction for
#'   fold 1. Default 0.5.
#'
#' @return A named list with elements:
#'   \describe{
#'     \item{fold_results}{Data frame: fold, train_weeks, test_weeks,
#'       mae, coverage_80.}
#'     \item{metrics}{Named vector with mean_mae, mean_coverage,
#'       coverage_se for quick access (e.g. \code{ev$metrics$mean_mae}).}
#'     \item{mean_mae}{Numeric. Mean MAE across folds.}
#'     \item{mean_coverage}{Numeric. Mean 80\% interval coverage.}
#'     \item{coverage_se}{Numeric. Standard error of coverage.}
#'     \item{calibration_verdict}{Character description of calibration.}
#'     \item{mae_trend}{Slope of MAE vs fold (negative = improving).}
#'     \item{n_folds_used}{Integer. Actual folds computed.}
#'   }
#' @author Praval J
#' @examples
#' data(sku_demand)
#' sku1 <- sku_demand[sku_demand$sku == "SKU_001", ]
#' ev <- cv_forecast_evaluate(sku1, n_folds = 5)
#' print(ev)
#' plot(ev)
#' ev$metrics
#'
#' @importFrom forecast ets stlf auto.arima
#' @importFrom stats ts window quantile sd lm coef rnorm
#' @importFrom graphics plot barplot abline legend par mtext axis points text rect segments polygon
#' @export
cv_forecast_evaluate <- function(demand_history,
                                 n_folds = 5L,
                                 min_train_frac = 0.5) {
  # ---- Input validation -----------------------------------------------
  if (!all(c("week", "quantity") %in% names(demand_history))) {
    stop("'demand_history' must have columns 'week' and 'quantity'.")
  }
  if ("sku" %in% names(demand_history) && length(unique(demand_history$sku)) > 1L) {
    stop(
      "'demand_history' contains multiple SKUs. Filter to a single SKU first, e.g.:\n",
      "  cv_forecast_evaluate(sku_demand[sku_demand$sku == \"SKU_001\", ])"
    )
  }
  demand_history <- demand_history[order(demand_history$week), ]
  n <- nrow(demand_history)
  if (n < 104) stop("At least 104 weeks required for rolling-origin CV.")
  if (n_folds < 2 || n_folds > 10) {
    stop("'n_folds' must be between 2 and 10.")
  }

  qty <- as.numeric(demand_history$quantity)

  # Seasonal ts (period=52) for stlf, auto.arima
  y <- stats::ts(qty, frequency = 52)

  min_train <- max(52L, floor(min_train_frac * n))
  remaining <- n - min_train
  fold_size <- max(4L, floor(remaining / n_folds))
  step <- fold_size

  fold_starts <- min_train + (seq_len(n_folds) - 1L) * step
  fold_starts <- fold_starts[fold_starts + fold_size <= n]
  actual_folds <- length(fold_starts)

  if (actual_folds == 0) {
    stop("Not enough data to create folds. Reduce n_folds or min_train_frac.")
  }

  fold_results <- vector("list", actual_folds)

  # ================================================================
  # Rolling-origin evaluation loop
  # ================================================================
  for (j in seq_len(actual_folds)) {
    train_end <- fold_starts[j]
    test_end <- min(train_end + fold_size, n)
    h <- test_end - train_end

    # Extract windows
    y_train <- stats::window(y, end = c(1, train_end))
    train_vec <- as.numeric(y_train)
    mean_tr <- mean(train_vec)

    # Non-seasonal ts (freq=1) for ETS -- avoids freq>24 error
    y_train_ns <- stats::ts(train_vec, frequency = 1)

    y_test <- as.numeric(
      stats::window(y,
        start = c(1, train_end + 1L),
        end = c(1, test_end)
      )
    )

    # ----------------------------------------------------------
    # Fit three base models on this fold's training window
    # ----------------------------------------------------------
    fc_ets <- tryCatch(
      {
        fit <- forecast::ets(y_train_ns)
        as.numeric(forecast::forecast(fit, h = h)$mean)
      },
      error = function(e) rep(mean_tr, h)
    )

    fc_stl <- tryCatch(
      {
        as.numeric(forecast::stlf(y_train, h = h, method = "arima")$mean)
      },
      error = function(e) rep(mean_tr, h)
    )

    fc_ar <- tryCatch(
      {
        fit <- forecast::auto.arima(y_train,
          d = 0, D = 0,
          max.p = 12, max.q = 0,
          max.P = 0, max.Q = 0,
          stepwise = TRUE
        )
        as.numeric(forecast::forecast(fit, h = h)$mean)
      },
      error = function(e) rep(mean_tr, h)
    )

    # ----------------------------------------------------------
    # Learn ensemble weights on an inner validation sub-window
    # ----------------------------------------------------------
    inner_val_start <- max(1L, floor(0.8 * train_end))
    inner_train_vec <- train_vec[seq_len(inner_val_start)]
    inner_val_vec <- train_vec[(inner_val_start + 1L):train_end]
    h_inner <- length(inner_val_vec)

    if (h_inner >= 4) {
      y_it_ns <- stats::ts(inner_train_vec, frequency = 1)
      y_it <- stats::ts(inner_train_vec, frequency = 52)

      fc_ets_iv <- tryCatch(
        {
          fit <- forecast::ets(y_it_ns)
          as.numeric(forecast::forecast(fit, h = h_inner)$mean)
        },
        error = function(e) rep(mean(inner_train_vec), h_inner)
      )

      fc_stl_iv <- tryCatch(
        {
          as.numeric(forecast::stlf(y_it, h = h_inner, method = "arima")$mean)
        },
        error = function(e) rep(mean(inner_train_vec), h_inner)
      )

      fc_ar_iv <- tryCatch(
        {
          fit <- forecast::auto.arima(y_it,
            d = 0, D = 0,
            max.p = 8, max.q = 0,
            max.P = 0, max.Q = 0,
            stepwise = TRUE
          )
          as.numeric(forecast::forecast(fit, h = h_inner)$mean)
        },
        error = function(e) rep(mean(inner_train_vec), h_inner)
      )

      F_iv <- cbind(fc_ets_iv, fc_stl_iv, fc_ar_iv)
      w <- .nnls_simplex(F_iv, inner_val_vec)

      fitted_iv <- as.numeric(F_iv %*% w)
      resid_pool <- inner_val_vec - fitted_iv
    } else {
      w <- c(1 / 3, 1 / 3, 1 / 3)
      resid_pool <- numeric(0)
    }

    # ----------------------------------------------------------
    # Ensemble point forecast for test window
    # ----------------------------------------------------------
    F_test <- cbind(fc_ets, fc_stl, fc_ar)
    point_fc <- pmax(as.numeric(F_test %*% w), 0)

    # ----------------------------------------------------------
    # Bootstrap prediction intervals
    # ----------------------------------------------------------
    resid_pool <- resid_pool[is.finite(resid_pool)]
    if (length(resid_pool) < 4) {
      resid_pool <- stats::rnorm(100, 0, stats::sd(train_vec))
    }

    boot_mat <- replicate(500, {
      eps <- sample(resid_pool, size = h, replace = TRUE)
      pmax(point_fc + eps, 0)
    })
    lower_80 <- apply(boot_mat, 1, stats::quantile, probs = 0.10)
    upper_80 <- apply(boot_mat, 1, stats::quantile, probs = 0.90)

    # ----------------------------------------------------------
    # MAE and coverage for this fold
    # ----------------------------------------------------------
    mae <- mean(abs(y_test - point_fc))
    coverage <- mean(y_test >= lower_80 & y_test <= upper_80)

    fold_results[[j]] <- data.frame(
      fold = j,
      train_weeks = train_end,
      test_weeks = h,
      mae = round(mae, 2),
      coverage_80 = round(coverage, 3),
      stringsAsFactors = FALSE
    )
  }

  # ================================================================
  # Aggregate results
  # ================================================================
  fold_df <- do.call(rbind, fold_results)
  mean_mae <- round(mean(fold_df$mae), 2)
  mean_coverage <- round(mean(fold_df$coverage_80), 3)
  coverage_se <- round(stats::sd(fold_df$coverage_80) /
    sqrt(actual_folds), 4)

  calibration_verdict <- if (abs(mean_coverage - 0.80) < 0.05) {
    "Well-calibrated"
  } else if (mean_coverage < 0.80) {
    "Overconfident (intervals too narrow -- actual coverage below 80%)"
  } else {
    "Conservative (intervals too wide -- actual coverage above 80%)"
  }

  mae_trend <- tryCatch(
    stats::coef(stats::lm(fold_df$mae ~ fold_df$fold))[2],
    error = function(e) NA_real_
  )

  metrics_vec <- c(
    mean_mae      = mean_mae,
    mean_coverage = mean_coverage,
    coverage_se   = coverage_se,
    mae_trend     = round(mae_trend, 4)
  )

  result <- list(
    fold_results        = fold_df,
    metrics             = metrics_vec,
    mean_mae            = mean_mae,
    mean_coverage       = mean_coverage,
    coverage_se         = coverage_se,
    calibration_verdict = calibration_verdict,
    mae_trend           = round(mae_trend, 4),
    n_folds_used        = actual_folds
  )
  class(result) <- "supplystat_cv"
  result
}


# ============================================================
#  Helper: emoji-style accuracy rating based on relative MAE
# ============================================================
.mae_grade <- function(mae, qty_mean) {
  if (is.na(qty_mean) || qty_mean == 0) {
    return("N/A")
  }
  pct <- mae / qty_mean * 100
  if (pct < 5) {
    "Excellent  [****]"
  } else if (pct < 15) {
    "Good       [*** ]"
  } else if (pct < 30) {
    "Fair       [**  ]"
  } else {
    "Needs work [*   ]"
  }
}

# ============================================================
#  Helper: plain-language coverage interpretation
# ============================================================
.coverage_plain <- function(mean_cov) {
  pct <- round(mean_cov * 100, 1)
  if (abs(mean_cov - 0.80) < 0.05) {
    sprintf(
      paste0(
        "The forecast uncertainty ranges captured the true demand\n",
        "  %.1f%% of the time -- right on target (goal: 80%%).\n",
        "  Confidence ranges are trustworthy for planning."
      ), pct
    )
  } else if (mean_cov < 0.80) {
    sprintf(
      paste0(
        "The forecast ranges hit the true demand only %.1f%% of the time\n",
        "  (goal: 80%%). The model is OVERCONFIDENT -- uncertainty\n",
        "  ranges are too narrow. Expect more surprises than planned."
      ), pct
    )
  } else {
    sprintf(
      paste0(
        "The forecast ranges captured %.1f%% of true demand\n",
        "  (goal: 80%%). The model is CONSERVATIVE -- ranges are\n",
        "  wider than necessary, leading to excess safety stock."
      ), pct
    )
  }
}

# ============================================================
#  Helper: plain-language MAE trend
# ============================================================
.trend_plain <- function(mae_trend) {
  if (is.na(mae_trend)) {
    return("Not enough folds to detect a trend.")
  }
  if (mae_trend < -0.5) {
    "Error is DECREASING across folds -- more history helps the model."
  } else if (mae_trend > 0.5) {
    "Error is INCREASING across folds -- check for data drift or outliers."
  } else {
    "Error is STABLE across folds -- the model does not degrade over time."
  }
}


# ============================================================
#  Enhanced print method
# ============================================================
#' Print cross-validation results with plain-language interpretation
#' @param x Output from \code{cv_forecast_evaluate()} (class supplystat_cv).
#' @param ... Additional arguments (ignored).
#' @export
print.supplystat_cv <- function(x, ...) {
  W <- 62 # console width
  hl <- strrep("-", W)
  hl2 <- strrep("=", W)

  # ---- Banner ---------------------------------------------------
  cat("\n", hl2, "\n", sep = "")
  cat("  DEMAND FORECAST QUALITY REPORT\n")
  cat("  Rolling-Origin Cross-Validation  |  ",
    x$n_folds_used, " test periods\n",
    sep = ""
  )
  cat(hl2, "\n\n", sep = "")

  # ---- What did we test? ----------------------------------------
  cat("WHAT WAS TESTED\n", hl, "\n", sep = "")
  cat(
    "  The forecast model was trained and tested ", x$n_folds_used,
    " separate times,\n",
    "  each time using ONLY past data to predict future demand.\n",
    "  This prevents the model from 'cheating' with data it\n",
    "  would not have had in a real forecasting situation.\n\n",
    sep = ""
  )

  # ---- Per-fold table with headers ------------------------------
  cat("RESULTS PER TEST PERIOD\n", hl, "\n", sep = "")
  cat(sprintf(
    "  %-6s  %-18s  %-12s  %-12s\n",
    "Period", "History Used",
    "Avg Error", "Range Hit Rate"
  ))
  cat(sprintf(
    "  %-6s  %-18s  %-12s  %-12s\n",
    "------", "----------------",
    "---------", "--------------"
  ))

  for (i in seq_len(nrow(x$fold_results))) {
    r <- x$fold_results[i, ]
    cov_str <- sprintf("%.0f%%  (goal 80%%)", r$coverage_80 * 100)
    cov_flag <- if (abs(r$coverage_80 - 0.80) < 0.05) {
      " OK"
    } else if (r$coverage_80 < 0.80) {
      " LOW"
    } else {
      " HIGH"
    }
    hist_str <- sprintf("%d wks of history", r$train_weeks)
    cat(sprintf(
      "  %-6s  %-18s  %-12s  %s%s\n",
      paste0("#", r$fold),
      hist_str,
      sprintf("%.2f units", r$mae),
      cov_str,
      cov_flag
    ))
  }

  cat("\n  'Avg Error'    = how many units off the forecast was,\n")
  cat("                   on average, each week (lower = better).\n")
  cat("  'Range Hit Rate' = how often the true demand fell inside\n")
  cat("                   the forecast's uncertainty band.\n\n")

  # ---- Overall accuracy -----------------------------------------
  cat("OVERALL FORECAST ACCURACY\n", hl, "\n", sep = "")

  # Estimate a rough average quantity for grading (stored if available)
  cat(sprintf("  Average weekly error  :  %.2f units\n", x$mean_mae))
  cat(sprintf(
    "  Error trend over time :  %s\n",
    if (!is.na(x$mae_trend) && x$mae_trend < 0) {
      sprintf("%.4f  (improving)", x$mae_trend)
    } else if (!is.na(x$mae_trend) && x$mae_trend > 0) {
      sprintf("%.4f  (worsening)", x$mae_trend)
    } else {
      "stable"
    }
  ))
  cat("\n  IN PLAIN ENGLISH:\n  ", .trend_plain(x$mae_trend), "\n\n", sep = "")

  # ---- Uncertainty calibration ----------------------------------
  cat("FORECAST UNCERTAINTY CALIBRATION\n", hl, "\n", sep = "")
  cat(sprintf(
    "  Mean range hit rate  :  %.1f%%  (target: 80.0%%)\n",
    x$mean_coverage * 100
  ))
  cat(sprintf(
    "  Margin of error      :  +/- %.1f%%\n",
    x$coverage_se * 100
  ))
  cat(sprintf("  Verdict              :  %s\n\n", x$calibration_verdict))
  cat("  IN PLAIN ENGLISH:\n  ", .coverage_plain(x$mean_coverage), "\n\n",
    sep = ""
  )

  # ---- Visual coverage bar chart --------------------------------
  cat("COVERAGE AT A GLANCE  (each block = 5%% of 80%% target)\n",
    hl, "\n",
    sep = ""
  )
  filled <- min(16L, round(x$mean_coverage * 100 / 5))
  target <- 16L # 80% / 5 = 16 blocks
  bar_str <- paste0(
    "  [",
    strrep("#", filled),
    strrep(".", target - filled),
    "]",
    sprintf("  %.1f%% achieved", x$mean_coverage * 100)
  )
  cat(bar_str, "\n")
  cat("   Goal: [################]  80.0%\n\n")

  # ---- Visual MAE sparkline ------------------------------------
  cat("ERROR BY PERIOD  (bar height = weekly error in units)\n",
    hl, "\n",
    sep = ""
  )
  maes <- x$fold_results$mae
  max_mae <- max(maes)
  bar_rows <- 5L
  for (row in seq(bar_rows, 1L)) {
    thresh <- max_mae * row / bar_rows
    cat("  ")
    for (m in maes) {
      cat(if (m >= thresh) " ##" else "   ")
    }
    cat(sprintf("  | %.1f\n", thresh))
  }
  cat("  ")
  for (i in seq_along(maes)) cat(sprintf(" P%d", i))
  cat("     (P = Period)\n\n")

  # ---- Quick access reminder ------------------------------------
  cat(hl2, "\n", sep = "")
  cat("  TIP: Run plot(ev) for a full visual dashboard.\n")
  cat("       Access raw numbers at any time via ev$metrics.\n")
  cat(hl2, "\n\n", sep = "")

  invisible(x)
}


# ============================================================
#  plot() method — v3: fixed scorecard + positive framing
# ============================================================
#' Plot a cross-validation dashboard
#'
#' Produces a 2x2 panel figure with:
#'   1. MAE per fold (bar chart + trend arrow)
#'   2. Coverage per fold vs 80\% target
#'   3. Learning curve (MAE vs training window)
#'   4. Text scorecard
#'
#' @param x   Output of \code{cv_forecast_evaluate()}.
#' @param main Figure title string.
#' @param ...  Passed to \code{par()}.
#' @export
plot.supplystat_cv <- function(
  x,
  main = "Demand Forecast Quality Dashboard",
  ...
) {
  fd <- x$fold_results
  nf <- nrow(fd)
  fld <- fd$fold

  # Palette
  C_BLUE <- "#2C6FAC"
  C_GREEN <- "#2E8B57"
  C_AMBER <- "#D4820A" # replaces harsh red for "off-target"
  C_ORANGE <- "#E67E22"
  C_GREY <- "#7F8C8D"
  C_DARK <- "#1C2833"

  old_par <- graphics::par(no.readonly = TRUE)
  on.exit(graphics::par(old_par), add = TRUE)

  # Layout — extra left margin so y-axis label doesn't clip;
  # taller top OMA for master title; wider right for legend room
  graphics::par(
    mfrow  = c(2, 2),
    oma    = c(2.5, 0.5, 4.5, 0.5),
    mar    = c(4.2, 5.2, 3.8, 3.5),
    mgp    = c(3.0, 0.7, 0),
    tcl    = -0.3,
    family = "sans",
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

  # ============================================================
  # Panel 1 — Forecast accuracy (MAE)
  # ============================================================
  y_max <- max(fd$mae) * 1.40

  bp <- graphics::barplot(
    fd$mae,
    col       = C_BLUE,
    border    = NA,
    ylim      = c(0, y_max),
    las       = 1,
    ylab      = "Avg weekly error  (units)",
    xlab      = "",
    names.arg = rep("", nf),
    cex.axis  = 0.78,
    cex.lab   = 0.82,
    space     = 0.55
  )

  graphics::text(bp, -y_max * 0.07,
    paste0("P", fld),
    xpd = TRUE, cex = 0.80,
    col = C_DARK, font = 2
  )
  graphics::mtext("Period",
    side = 1, line = 2.5,
    cex = 0.72, col = C_GREY
  )

  # Value labels: white inside bars
  graphics::text(bp, fd$mae * 0.5,
    sprintf("%.1f", fd$mae),
    cex = 0.72, col = "white", font = 2
  )

  # Positive trend annotation
  if (!is.na(x$mae_trend) && nf >= 2) {
    ft <- stats::lm(fd$mae ~ fld)$fitted.values
    graphics::lines(bp, ft, col = C_ORANGE, lwd = 2, lty = 2)
    lbl <- if (x$mae_trend < 0) "(v) Improving" else "(^) Watch"
    graphics::text(max(bp) + 0.1,
      utils::tail(ft, 1) + y_max * 0.05,
      lbl,
      adj = c(0, 0.5), xpd = TRUE,
      cex = 0.66, col = C_ORANGE, font = 2
    )
  }

  panel_title(
    "HOW ACCURATE ARE THE FORECASTS?",
    "Lower bar = smaller weekly error = better"
  )

  # ============================================================
  # Panel 2 — Coverage (kept shorter title to avoid clip)
  # ============================================================
  cov_pct <- fd$coverage_80 * 100
  # Positive framing: near-misses shown in amber, not red
  bar_cols <- ifelse(abs(cov_pct - 80) <= 10, C_GREEN, C_AMBER)

  bp2 <- graphics::barplot(
    cov_pct,
    col       = bar_cols,
    border    = NA,
    ylim      = c(0, 118),
    las       = 1,
    ylab      = "% of weeks within forecast range",
    xlab      = "",
    names.arg = rep("", nf),
    cex.axis  = 0.78,
    cex.lab   = 0.82,
    space     = 0.55
  )

  graphics::text(bp2, -8,
    paste0("P", fld),
    xpd = TRUE, cex = 0.80,
    col = C_DARK, font = 2
  )
  graphics::mtext("Period",
    side = 1, line = 2.5,
    cex = 0.72, col = C_GREY
  )

  graphics::abline(h = 80, col = C_ORANGE, lwd = 2, lty = 2)
  graphics::text(bp2[1] - 0.3, 83,
    "80% goal",
    adj = c(0, 0),
    cex = 0.68, col = C_ORANGE, font = 2, xpd = TRUE
  )

  # Value labels inside bars (white)
  graphics::text(bp2, pmax(cov_pct * 0.5, 6),
    sprintf("%.0f%%", cov_pct),
    cex = 0.74, col = "white", font = 2
  )

  # Small legend pushed to right margin, not inside bars
  graphics::legend(
    x = max(bp2) + 0.55,
    y = 118,
    legend = c("Near target", "Building"),
    fill = c(C_GREEN, C_AMBER),
    border = NA, bty = "n",
    cex = 0.64, xpd = TRUE,
    y.intersp = 1.3
  )

  panel_title(
    "ARE FORECAST RANGES RELIABLE?",
    "Green = close to 80% goal  |  Amber = still improving"
  )

  # ============================================================
  # Panel 3 — Learning curve
  # ============================================================
  x_rng <- range(fd$train_weeks)
  y_rng <- c(0, max(fd$mae) * 1.35)

  graphics::plot(
    NA,
    xlim = x_rng + c(-8, 8),
    ylim = y_rng,
    xlab = "Weeks of history used for training",
    ylab = "Avg weekly error  (units)",
    las = 1, cex.axis = 0.78, cex.lab = 0.82, main = ""
  )

  polygon(
    c(fd$train_weeks, rev(fd$train_weeks)),
    c(fd$mae, rep(0, nf)),
    col = adjustcolor(C_BLUE, 0.12), border = NA
  )

  graphics::lines(fd$train_weeks, fd$mae, col = C_BLUE, lwd = 2.5)
  graphics::points(fd$train_weeks, fd$mae,
    pch = 21, bg = C_BLUE, col = "white",
    cex = 1.5, lwd = 1.5
  )

  graphics::text(fd$train_weeks,
    fd$mae + y_rng[2] * 0.10,
    paste0("P", fld),
    cex = 0.70, col = C_GREY, font = 2
  )

  panel_title(
    "DOES MORE DATA IMPROVE ACCURACY?",
    "Downward slope = model gets better as history grows"
  )

  # ============================================================
  # Panel 4 — Safety vs Accuracy Trade-off (Coverage vs MAE)
  # ============================================================
  graphics::plot(
    NA,
    xlim = c(min(60, min(cov_pct) - 5), max(100, max(cov_pct) + 5)),
    ylim = c(0, y_max),
    xlab = "Interval Coverage (%)",
    ylab = "Mean Absolute Error (units)",
    las = 1, cex.axis = 0.78, cex.lab = 0.82, main = ""
  )

  # Quadrant / Target lines
  graphics::abline(v = 80, col = C_ORANGE, lwd = 2, lty = 2)
  graphics::abline(h = x$mean_mae, col = adjustcolor(C_GREY, 0.5), lwd = 1.5, lty = 3)

  # Quadrant background colors for aesthetics
  graphics::rect(80, 0, 110, x$mean_mae, col = adjustcolor(C_GREEN, 0.05), border = NA)
  graphics::rect(0, x$mean_mae, 80, y_max * 1.5, col = adjustcolor(C_AMBER, 0.05), border = NA)

  # Plot points
  graphics::points(
    cov_pct, fd$mae,
    pch = 21, bg = C_BLUE, col = "white", cex = 1.8, lwd = 1.5
  )

  # Data Labels
  graphics::text(cov_pct, fd$mae + y_max * 0.08,
    paste0("P", fld),
    cex = 0.70, col = C_DARK, font = 2
  )

  # Annotations
  graphics::text(80 + 1, y_max * 0.95, "Target: 80% \u2192",
    adj = c(0, 1), cex = 0.68, col = C_ORANGE, font = 2
  )
  graphics::text(min(60, min(cov_pct) - 4), x$mean_mae + y_max * 0.03, "Avg Error",
    adj = c(0, 0), cex = 0.68, col = C_GREY, font = 3
  )

  panel_title(
    "ERROR VS REQUIRED SAFETY TRADE-OFF",
    "Ideal: Bottom-Right quadrant (high coverage, low error) limit"
  )

  # ============================================================
  # Outer titles
  # ============================================================
  graphics::mtext(main,
    outer = TRUE, side = 3, line = 3.0,
    cex = 1.18, font = 2, col = C_DARK
  )
  graphics::mtext(
    paste0(
      "Based on ", x$n_folds_used,
      " rolling test periods   |   80% prediction interval target"
    ),
    outer = TRUE, side = 3, line = 1.5,
    cex = 0.70, font = 3, col = C_GREY
  )
  graphics::mtext(
    paste0(
      "P1 = earliest period  |  Each period trains on strictly past data",
      "  |  Higher P = more history available"
    ),
    outer = TRUE, side = 1, line = 1.2,
    cex = 0.60, col = C_GREY
  )

  invisible(x)
}
