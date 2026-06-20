#' Segment SKUs by Demand Pattern via k-means Clustering
#'
#' Groups all products in a demand history into clusters based on six features
#' computed from each product's weekly demand. Products within a cluster share
#' similar demand dynamics and should be managed with similar forecasting and
#' stocking policies.
#'
#' @param demand_history A data frame with columns \code{sku} (character),
#'   \code{week} (Date), and \code{quantity} (integer). Long format -- the
#'   full \code{sku_demand} dataset can be passed directly.
#' @param k_max Integer. Maximum number of clusters to evaluate. Default 8.
#' @param seed Integer. Random seed for k-means initialisation. Default 42.
#'
#' @return A list with elements:
#'   \describe{
#'     \item{assignments}{Data frame: sku, cluster label (integer), profile name}
#'     \item{cluster_profiles}{Data frame: cluster summary with feature centroids
#'       and recommended forecasting approach}
#'     \item{wcss}{Named vector of WCSS values for k=1..k_max (elbow plot data)}
#'     \item{optimal_k}{The chosen k from the elbow method}
#'     \item{feature_matrix}{The standardised feature matrix (for diagnostics)}
#'   }
#'
#' @examples
#' data(sku_demand)
#' seg <- segment_skus(sku_demand)
#' print(seg$cluster_profiles[, c("cluster", "n_skus", "profile", "recommendation")])
#'
#' @importFrom stats kmeans sd var lm coef stl median
#' @export
segment_skus <- function(demand_history, k_max = 8L, seed = 42L) {
  # --- Input validation ---
  required_cols <- c("sku", "week", "quantity")
  if (!all(required_cols %in% names(demand_history))) {
    stop("'demand_history' must have columns: sku, week, quantity.")
  }

  skus <- unique(demand_history$sku)
  n_skus <- length(skus)
  if (n_skus < 4) {
    stop("At least 4 SKUs required for meaningful segmentation.")
  }
  if (k_max >= n_skus) {
    k_max <- n_skus - 1L
  }

  # ================================================================
  # Step 1: Feature engineering -- one row per SKU
  # ================================================================
  feature_list <- lapply(skus, function(s) {
    d <- demand_history[demand_history$sku == s, ]
    d <- d[order(d$week), ]
    x <- d$quantity
    n <- length(x)

    # Mean
    avg_demand <- mean(x)

    # Coefficient of variation (handle zero mean)
    sigma <- stats::sd(x)
    cv <- if (avg_demand > 1e-6) sigma / avg_demand else 0

    # Trend slope: OLS of quantity on integer time index
    # Normalised by avg_demand to prevent high-volume dominance
    trend_slope <- stats::coef(stats::lm(x ~ seq_len(n)))[2]
    trend_slope <- trend_slope / (avg_demand + 1e-6) # dimensionless relative slope

    # Seasonality strength: variance of seasonal / total variance
    # Use STL if enough data, else set to 0
    seas_strength <- 0
    if (n >= 104) {
      tryCatch(
        {
          ts_obj <- stats::ts(x, frequency = 52)
          stl_fit <- stats::stl(ts_obj, s.window = "periodic", robust = TRUE)
          seasonal <- stl_fit$time.series[, "seasonal"]
          seas_strength <- stats::var(seasonal) / (stats::var(x) + 1e-9)
          seas_strength <- min(seas_strength, 1)
        },
        error = function(e) NULL
      )
    }

    # Intermittency rate: proportion of zero weeks
    intermittency <- mean(x == 0)

    # Skewness: third standardised central moment
    skewness <- if (sigma > 1e-9) mean((x - avg_demand)^3) / (sigma^3) else 0

    data.frame(
      sku              = s,
      avg_demand       = avg_demand,
      cv               = cv,
      trend_slope      = trend_slope,
      seas_strength    = seas_strength,
      intermittency    = intermittency,
      skewness         = skewness,
      stringsAsFactors = FALSE
    )
  })

  feature_df <- do.call(rbind, feature_list)
  feature_cols <- c(
    "avg_demand", "cv", "trend_slope",
    "seas_strength", "intermittency", "skewness"
  )
  X_raw <- as.matrix(feature_df[, feature_cols])

  # ================================================================
  # Step 2: Standardise features to zero mean, unit variance
  # z_ij = (x_ij - mean_j) / sd_j
  # ================================================================
  col_means <- colMeans(X_raw)
  col_sds <- apply(X_raw, 2, stats::sd)
  col_sds[col_sds < 1e-9] <- 1 # avoid division by zero for constant features
  X_std <- sweep(sweep(X_raw, 2, col_means, "-"), 2, col_sds, "/")

  # ================================================================
  # Step 3: Elbow method -- compute WCSS for k = 1..k_max
  # WCSS(k) = sum of squared distances from each point to its cluster centre
  # ================================================================
  set.seed(seed)
  wcss_vec <- numeric(k_max)
  for (k in seq_len(k_max)) {
    km <- stats::kmeans(X_std, centers = k, nstart = 25, iter.max = 300)
    wcss_vec[k] <- km$tot.withinss
  }
  names(wcss_vec) <- paste0("k=", seq_len(k_max))

  # Elbow via second difference (discrete curvature)
  # k* = argmax_k [WCSS(k-1) - 2*WCSS(k) + WCSS(k+1)]
  if (k_max >= 3) {
    second_diff <- wcss_vec[1:(k_max - 2)] - 2 * wcss_vec[2:(k_max - 1)] +
      wcss_vec[3:k_max]
    optimal_k <- which.max(second_diff) + 1L
    optimal_k <- max(2L, min(optimal_k, k_max - 1L))
  } else {
    optimal_k <- 2L
  }

  # ================================================================
  # Step 4: Final k-means with optimal_k
  # ================================================================
  set.seed(seed)
  final_km <- stats::kmeans(X_std,
    centers = optimal_k,
    nstart = 50, iter.max = 500
  )

  # ================================================================
  # Step 5: Profile clusters in original feature space
  # ================================================================
  cluster_labels <- final_km$cluster
  profile_list <- lapply(seq_len(optimal_k), function(k) {
    idx <- which(cluster_labels == k)
    sub <- X_raw[idx, , drop = FALSE]
    cents <- colMeans(sub)

    # Derive human-readable label from dominant centroid characteristics
    volume <- if (cents["avg_demand"] > median(X_raw[, "avg_demand"])) "High" else "Low"
    seasonal <- if (cents["seas_strength"] > 0.2) "Seasonal" else "Non-seasonal"
    interm <- if (cents["intermittency"] > 0.15) "Intermittent" else "Continuous"
    trending <- if (cents["trend_slope"] < -0.05) "Declining" else if (cents["trend_slope"] > 0.05) "Growing" else "Stable"

    profile <- paste(
      volume, "volume,", trending, ifelse(interm == "Intermittent",
        ", Intermittent", ""
      ),
      ifelse(seasonal == "Seasonal", ", Seasonal", "")
    )

    recom <- if (interm == "Intermittent") {
      "High safety stock multiple; review reorder frequency"
    } else if (seasonal == "Seasonal") {
      "STL decomposition forecast; simulation-based safety stock"
    } else if (trending == "Declining") {
      "Trend-adjusted smoothing; candidate for discontinuation review"
    } else {
      "Exponential smoothing; formula safety stock acceptable"
    }

    data.frame(
      cluster          = k,
      n_skus           = length(idx),
      profile          = trimws(profile),
      avg_demand       = round(cents["avg_demand"], 1),
      cv               = round(cents["cv"], 3),
      trend_slope      = round(cents["trend_slope"], 4),
      seas_strength    = round(cents["seas_strength"], 3),
      intermittency    = round(cents["intermittency"], 3),
      skewness         = round(cents["skewness"], 3),
      recommendation   = recom,
      stringsAsFactors = FALSE
    )
  })
  cluster_profiles <- do.call(rbind, profile_list)

  assignments <- data.frame(
    sku     = feature_df$sku,
    cluster = cluster_labels,
    stringsAsFactors = FALSE
  )
  assignments <- merge(assignments,
    cluster_profiles[, c("cluster", "profile", "recommendation")],
    by = "cluster"
  )

  result <- list(
    assignments      = assignments,
    cluster_profiles = cluster_profiles,
    wcss             = wcss_vec,
    optimal_k        = optimal_k,
    feature_matrix   = X_std
  )
  class(result) <- "supplystat_segments"
  result
}


#' Print method for supplystat_segments output
#' @param x Output from segment_skus() (class supplystat_segments)
#' @param ... Additional arguments (ignored)
#' @export
print.supplystat_segments <- function(x, ...) {
  cat(sprintf(
    "SKU Segmentation: %d clusters (chosen by elbow method)\n\n",
    x$optimal_k
  ))
  for (i in seq_len(nrow(x$cluster_profiles))) {
    p <- x$cluster_profiles[i, ]
    cat(sprintf("Cluster %d (%d SKUs): %s\n", p$cluster, p$n_skus, p$profile))
    cat(sprintf(
      "  avg_demand=%.0f  cv=%.2f  seasonality=%.2f  intermittency=%.2f\n",
      p$avg_demand, p$cv, p$seas_strength, p$intermittency
    ))
    cat(sprintf("  Recommended approach: %s\n\n", p$recommendation))
  }
  invisible(x)
}

# ============================================================
#  plot() method — 4-panel visual dashboard for segment_skus
# ============================================================
#' Plot an SKU segmentation dashboard
#'
#' Produces a 2x2 panel figure:
#' \enumerate{
#'   \item Elbow method curve showing optimal k
#'   \item Cluster size distribution
#'   \item Principal Component scatter plot showing cluster separation
#'   \item Business Profile Map (Avg Demand vs CV)
#' }
#' @param x A supplystat_segments object.
#' @param main Overall figure title.
#' @param ... Additional arguments passed to \code{par()}.
#' @importFrom graphics plot barplot points lines abline text legend mtext rect
#' @importFrom stats prcomp
#' @export
plot.supplystat_segments <- function(x, main = "SKU Segmentation Dashboard", ...) {
  # Colour Palette (Vibrant and Professional)
  C_CL <- c("#6B48FF", "#D926A9", "#00C896", "#FFB020", "#FF5C00", "#18B5B1", "#8BA3B6", "#E74C3C")
  C_DARK <- "#2B3440"
  C_GREY <- "#8BA3B6"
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

  k_opt <- x$optimal_k

  # ============================================================
  # Panel 1: Elbow Method Curve
  # ============================================================
  kv <- seq_along(x$wcss)
  wcss <- as.numeric(x$wcss)
  graphics::plot(kv, wcss,
    type = "b",
    pch = 21, bg = "white", col = C_DARK, lwd = 2, cex = 1.5,
    las = 1, xlab = "Number of Clusters (k)", ylab = "Total Within-Cluster Sum of Squares",
    main = ""
  )
  # Highlight optimal_k
  graphics::points(k_opt, wcss[k_opt], pch = 21, bg = C_CL[1], col = "white", cex = 2.5, lwd = 2)
  graphics::abline(v = k_opt, col = adjustcolor(C_CL[1], 0.5), lty = 2, lwd = 2)
  graphics::text(k_opt + 0.2, wcss[k_opt], paste("Optimal k =", k_opt),
    adj = c(0, 0), col = C_CL[1], font = 2, cex = 0.8
  )

  panel_title("ALGORITHM OPTIMISATION", "The 'elbow' shows the optimal number of segments")

  # ============================================================
  # Panel 2: Cluster Sizes
  # ============================================================
  sizes <- x$cluster_profiles$n_skus
  names(sizes) <- paste("Cluster", x$cluster_profiles$cluster)
  bp <- graphics::barplot(sizes,
    col = C_CL[1:k_opt], border = NA,
    las = 1, ylab = "Number of SKUs", ylim = c(0, max(sizes) * 1.2),
    main = "", cex.names = 0.8
  )
  graphics::text(bp, sizes + max(sizes) * 0.05, paste0(sizes, " SKUs"),
    col = C_DARK, font = 2, cex = 0.8
  )

  panel_title("SEGMENT SIZES", "How the portfolio is distributed")

  # ============================================================
  # Panel 3: PCA Scatter Plot
  # ============================================================
  pca <- stats::prcomp(x$feature_matrix, center = FALSE, scale. = FALSE)
  pc1 <- pca$x[, 1]
  pc2 <- pca$x[, 2]
  clusters <- x$assignments$cluster

  graphics::plot(pc1, pc2,
    pch = 21,
    bg = adjustcolor(C_CL[clusters], 0.7), col = "white", cex = 1.5,
    las = 1, xlab = "Principal Component 1", ylab = "Principal Component 2",
    main = ""
  )
  # Centroids
  for (k in 1:k_opt) {
    ck_idx <- which(clusters == k)
    if (length(ck_idx) > 0) {
      graphics::points(mean(pc1[ck_idx]), mean(pc2[ck_idx]),
        pch = 23, bg = C_DARK, col = "white", cex = 2
      )
      graphics::text(mean(pc1[ck_idx]), mean(pc2[ck_idx]) + max(abs(pc2)) * 0.1,
        paste("C", k, sep = ""),
        font = 2, col = C_DARK, cex = 0.8
      )
    }
  }

  panel_title("SEGMENT SEPARATION", "Projected view of all 6 mathematical features")

  # ============================================================
  # Panel 4: Business Profile Map (Avg Demand vs CV)
  # ============================================================
  avg_d <- x$cluster_profiles$avg_demand
  cv <- x$cluster_profiles$cv
  graphics::plot(avg_d, cv,
    pch = 21, bg = C_CL[1:k_opt], col = "white", cex = pmax(2, (sizes / max(sizes)) * 4),
    las = 1, xlab = "Average Weekly Demand (Volume)", ylab = "Coefficient of Variation (Volatility)",
    main = ""
  )

  for (k in 1:k_opt) {
    graphics::text(avg_d[k], cv[k], as.character(k), font = 2, col = "white", cex = 0.8)
  }
  graphics::abline(h = mean(cv), lty = 3, col = C_GREY)
  graphics::abline(v = mean(avg_d), lty = 3, col = C_GREY)

  panel_title("BUSINESS PROFILE MAP", "Bubble size is relative cluster size. Number corresponds to cluster")

  # ============================================================
  # Outer master title
  # ============================================================
  graphics::mtext(main, outer = TRUE, side = 3, line = 3.0, cex = 1.18, font = 2, col = C_DARK)
  graphics::mtext(paste0("k-means Clustering into ", k_opt, " dynamic groups  |  Based on 6 normalized statistical features"),
    outer = TRUE, side = 3, line = 1.5, cex = 0.70, font = 3, col = C_GREY
  )

  invisible(x)
}
