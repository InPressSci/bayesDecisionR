plot_decision_boundary <- function(c_fp = 1.0, c_i = 0.2,
                                   mu_range = c(-2, 2),
                                   sigma_range = c(0.1, 2),
                                   resolution = 100,
                                   add_points = NULL, ...) {
  threshold <- 1 - c_i / c_fp

  mu_grid <- seq(mu_range[1], mu_range[2], length.out = resolution)
  sigma_grid <- seq(sigma_range[1], sigma_range[2], length.out = resolution)

  action_matrix <- matrix(NA_character_, nrow = resolution, ncol = resolution)

  for (i in seq_along(mu_grid)) {
    for (j in seq_along(sigma_grid)) {
      p_pos <- 1 - pnorm(0, mu_grid[i], sigma_grid[j])
      if (p_pos > threshold) action_matrix[i, j] <- "positive"
      else if (p_pos < (1 - threshold)) action_matrix[i, j] <- "negative"
      else action_matrix[i, j] <- "inconclusive"
    }
  }

  cols <- c(positive = rgb(0.2, 0.7, 0.2, 0.6),
            negative = rgb(0.8, 0.2, 0.2, 0.6),
            inconclusive = rgb(0.6, 0.6, 0.6, 0.6))

  color_matrix <- matrix(cols[action_matrix], nrow = resolution)

  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar))

  par(mar = c(4.5, 4.5, 3, 1))
  plot(NA, xlim = mu_range, ylim = sigma_range,
       xlab = expression(paste("Posterior mean ", mu[post])),
       ylab = expression(paste("Posterior SD ", sigma[post])),
       main = substitute(
         paste("Decision boundary (", c[FP], " = ", cfp, ", ", c[I], " = ", ci, ")"),
         list(cfp = c_fp, ci = c_i)
       ), ...)

  for (i in seq_along(mu_grid)) {
    for (j in seq_along(sigma_grid)) {
      rect(mu_grid[i] - diff(mu_grid)[1]/2,
           sigma_grid[j] - diff(sigma_grid)[1]/2,
           mu_grid[i] + diff(mu_grid)[1]/2,
           sigma_grid[j] + diff(sigma_grid)[1]/2,
           col = color_matrix[i, j], border = NA)
    }
  }

  abline(v = 0, lty = 2, col = "black")

  legend("topright",
         legend = c(paste0("Positive (P>", round(threshold, 2), ")"),
                    "Inconclusive",
                    paste0("Negative (P<", round(1 - threshold, 2), ")")),
         fill = cols[c("positive", "inconclusive", "negative")],
         border = NA, bty = "n", cex = 0.8)

  if (!is.null(add_points) && is.data.frame(add_points)) {
    points(add_points$mu_post, add_points$sigma_post,
           pch = 16, cex = 0.5, col = rgb(0, 0, 0, 0.5))
  }

  invisible(list(mu_grid = mu_grid, sigma_grid = sigma_grid,
                 action_matrix = action_matrix, threshold = threshold))
}

plot_base_rate <- function(br_data, highlight_pi1 = NULL, ...) {
  methods <- unique(br_data$method)
  cols <- c("NHST" = "black", "Bayes-0.95" = "blue",
            "Bayes-Optimal" = "red", "Bayes-Factor" = "purple")

  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar))
  par(mar = c(4.5, 4.5, 3, 1))

  ylim <- range(br_data$global_el, na.rm = TRUE)

  plot(NA, xlim = c(0, 1), ylim = ylim,
       xlab = expression(paste("Base rate ", pi[1], " = P(H"[1], ")")),
       ylab = "Global expected loss",
       main = "Expected loss vs base rate of true effects", ...)

  ltys <- c(1, 2, 4, 3)
  for (i in seq_along(methods)) {
    sub <- br_data[br_data$method == methods[i], ]
    lines(sub$pi1, sub$global_el,
          col = cols[methods[i]], lwd = 2, lty = ltys[i])
  }

  legend("topright", legend = methods,
         col = cols[methods], lwd = 2, lty = ltys,
         bty = "n", cex = 0.8)

  if (!is.null(highlight_pi1)) {
    for (nm in names(highlight_pi1)) {
      abline(v = highlight_pi1[nm], lty = 3, col = "gray40")
      mtext(nm, side = 3, at = highlight_pi1[nm], cex = 0.6, line = 0.3)
    }
  }
}

plot_loss_surface <- function(cal_data, n_show = NULL, delta_show = NULL) {
  if (is.null(n_show)) n_show <- unique(cal_data$n)[1]
  if (is.null(delta_show)) delta_show <- max(cal_data$delta[cal_data$delta > 0])

  sub <- cal_data[cal_data$n == n_show & cal_data$delta == delta_show, ]
  if (nrow(sub) == 0) stop("No data for the specified n and delta.")

  cfps <- sort(unique(sub$c_fp))
  cis <- sort(unique(sub$c_i))

  mat <- matrix(NA, nrow = length(cfps), ncol = length(cis))
  for (i in seq_along(cfps)) {
    for (j in seq_along(cis)) {
      row <- sub[sub$c_fp == cfps[i] & sub$c_i == cis[j], ]
      if (nrow(row) > 0) mat[i, j] <- row$advantage[1]
    }
  }

  col_func <- colorRampPalette(c("#d62728", "white", "#377EB8"))
  max_abs <- max(abs(mat), na.rm = TRUE)
  breaks <- seq(-max_abs, max_abs, length.out = 21)
  colors <- col_func(20)

  oldpar <- par(no.readonly = TRUE)
  on.exit(par(oldpar))
  par(mar = c(4.5, 4.5, 3, 5))

  image(cfps, cis, mat, breaks = breaks, col = colors,
        xlab = expression(c[FP]), ylab = expression(c[I]),
        main = substitute(
          paste("NHST advantage over Bayes-Optimal (n=", nv, ", ", delta, "=", dv, ")"),
          list(nv = n_show, dv = delta_show)
        ))

  for (i in seq_along(cfps)) {
    for (j in seq_along(cis)) {
      if (!is.na(mat[i, j]))
        text(cfps[i], cis[j], sprintf("%.2f", mat[i, j]), cex = 0.6)
    }
  }

  mtext("Blue: Bayes wins | Red: NHST wins", side = 1, line = 3, cex = 0.8)
}
