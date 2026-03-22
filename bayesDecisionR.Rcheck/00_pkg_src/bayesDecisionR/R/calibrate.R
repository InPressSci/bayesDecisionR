calibrate_loss <- function(n = 5, delta = c(0, 0.5),
                           c_fp_range = seq(0.5, 2.0, 0.5),
                           c_i_range = seq(0.05, 0.5, 0.05),
                           tau = 1.0, reps = 2000, pi1 = 0.5,
                           simulate = FALSE) {

  results <- list()
  idx <- 1

  for (cfp in c_fp_range) {
    for (ci in c_i_range) {
      threshold <- 1 - ci / cfp
      if (threshold <= 0.5 || threshold >= 1) next

      for (nv in n) {
        for (dv in delta) {

          if (!simulate) {
            el <- expected_loss(nv, dv, c_fp = cfp, c_i = ci,
                                tau = tau, reps = reps)
            el_bopt <- el$expected_loss[el$method == "Bayes-Optimal"]
            el_nhst <- el$expected_loss[el$method == "NHST"]
          } else {
            yc <- matrix(rnorm(reps * nv, mean = 0, sd = 1), nrow = reps)
            yt <- matrix(rnorm(reps * nv, mean = dv, sd = 1), nrow = reps)

            mc <- rowMeans(yc)
            mt <- rowMeans(yt)
            vc <- apply(yc, 1, var)
            vt <- apply(yt, 1, var)
            sp2 <- ((nv - 1) * vc + (nv - 1) * vt) / (2 * nv - 2)
            se2 <- 2 * sp2 / nv
            d_obs <- mt - mc

            sigma2_post <- 1 / (1 / tau^2 + 1 / se2)
            mu_post <- sigma2_post * (d_obs / se2)
            sigma_post <- sqrt(sigma2_post)
            p_pos <- 1 - pnorm(0, mu_post, sigma_post)

            bopt_dec <- ifelse(p_pos > threshold, "positive",
                               ifelse(p_pos < (1 - threshold), "negative",
                                      "inconclusive"))

            tstat <- d_obs / sqrt(se2)
            pval <- 2 * (1 - pt(abs(tstat), df = 2 * nv - 2))
            nhst_dec <- ifelse(pval < 0.05 & d_obs > 0, "positive",
                               ifelse(pval < 0.05 & d_obs < 0, "negative",
                                      "inconclusive"))

            compute_loss <- function(dec) {
              loss <- rep(0, length(dec))
              if (dv > 0.05) {
                loss[dec == "negative"] <- cfp
                loss[dec == "inconclusive"] <- ci
              } else {
                loss[dec == "positive"] <- cfp
                loss[dec == "negative"] <- cfp
              }
              loss
            }

            el_bopt <- mean(compute_loss(bopt_dec))
            el_nhst <- mean(compute_loss(nhst_dec))
          }

          results[[idx]] <- data.frame(
            c_fp = cfp, c_i = ci, threshold = threshold,
            n = nv, delta = dv,
            el_bayesopt = el_bopt, el_nhst = el_nhst,
            advantage = el_nhst - el_bopt,
            optimal_method = ifelse(el_bopt < el_nhst, "Bayes-Optimal", "NHST"),
            stringsAsFactors = FALSE
          )
          idx <- idx + 1
        }
      }
    }
  }

  out <- do.call(rbind, results)

  out_global <- list()
  gi <- 1
  for (cfp in unique(out$c_fp)) {
    for (ci in unique(out$c_i)) {
      for (nv in unique(out$n)) {
        sub <- out[out$c_fp == cfp & out$c_i == ci & out$n == nv, ]
        null_rows <- sub[sub$delta <= 0.05, ]
        effect_rows <- sub[sub$delta > 0.05, ]
        if (nrow(null_rows) > 0 && nrow(effect_rows) > 0) {
          gel_bopt <- (1 - pi1) * mean(null_rows$el_bayesopt) + pi1 * mean(effect_rows$el_bayesopt)
          gel_nhst <- (1 - pi1) * mean(null_rows$el_nhst) + pi1 * mean(effect_rows$el_nhst)
          out_global[[gi]] <- data.frame(
            c_fp = cfp, c_i = ci, n = nv,
            global_el_bayesopt = gel_bopt, global_el_nhst = gel_nhst,
            global_optimal = ifelse(gel_bopt < gel_nhst, "Bayes-Optimal", "NHST"),
            stringsAsFactors = FALSE
          )
          gi <- gi + 1
        }
      }
    }
  }
  attr(out, "global") <- if (length(out_global) > 0) do.call(rbind, out_global) else NULL
  out
}

optimal_alpha <- function(n, delta1, c_fp = 1.0, c_i = 0.2, pi1 = 0.5) {
  df <- 2 * n - 2
  se <- sqrt(2 / n)
  ncp <- delta1 / se

  el_func <- function(alpha) {
    crit <- qt(1 - alpha / 2, df)
    power <- 1 - pt(crit, df, ncp = ncp) + pt(-crit, df, ncp = ncp)
    beta <- 1 - power
    (1 - pi1) * alpha * c_fp + pi1 * beta * c_i
  }

  opt <- optimize(el_func, interval = c(1e-6, 0.5))

  crit_005 <- qt(0.975, df)
  power_005 <- 1 - pt(crit_005, df, ncp = ncp) + pt(-crit_005, df, ncp = ncp)
  el_005 <- (1 - pi1) * 0.05 * c_fp + pi1 * (1 - power_005) * c_i

  crit_opt <- qt(1 - opt$minimum / 2, df)
  power_opt <- 1 - pt(crit_opt, df, ncp = ncp) + pt(-crit_opt, df, ncp = ncp)

  list(
    alpha_opt = opt$minimum,
    power_at_opt = power_opt,
    expected_loss_opt = opt$objective,
    expected_loss_005 = el_005
  )
}

base_rate_analysis <- function(n = 5, deltas = c(0, 0.2, 0.5, 0.8),
                               pi1_range = seq(0.01, 0.99, 0.01),
                               c_fp = 1.0, c_i = 0.2, tau = 1.0,
                               reps = 3000,
                               effect_sizes = NULL, p_values = NULL,
                               conf_level = 0.95, B = 1000) {
  el_list <- list()
  for (d in deltas) {
    el_list[[as.character(d)]] <- expected_loss(n, d, c_fp, c_i, tau, reps)
  }

  methods <- c("NHST", "Bayes-0.95", "Bayes-Optimal", "Bayes-Factor")
  results <- list()
  idx <- 1

  for (meth in methods) {
    el_null <- el_list[["0"]]$expected_loss[el_list[["0"]]$method == meth]
    el_effects <- sapply(deltas[deltas > 0], function(d) {
      el_list[[as.character(d)]]$expected_loss[el_list[[as.character(d)]]$method == meth]
    })
    el_effect_mean <- mean(el_effects)

    for (pi1 in pi1_range) {
      results[[idx]] <- data.frame(
        pi1 = pi1, method = meth,
        global_el = (1 - pi1) * el_null + pi1 * el_effect_mean,
        stringsAsFactors = FALSE
      )
      idx <- idx + 1
    }
  }

  result <- do.call(rbind, results)

  has_data <- !is.null(effect_sizes) || !is.null(p_values)

  if (has_data) {
    if (!is.null(effect_sizes)) {
      est <- estimate_pi1(effect_sizes = effect_sizes, method = "mixture")
      est_method <- "mixture"
    } else {
      est <- estimate_pi1(p_values = p_values, method = "storey")
      est_method <- "storey"
    }
    pi1_hat <- est$pi1

    boot_pi1 <- numeric(B)
    for (b in seq_len(B)) {
      if (!is.null(effect_sizes)) {
        idx_b <- sample.int(length(effect_sizes), replace = TRUE)
        boot_est <- tryCatch(
          estimate_pi1(effect_sizes = effect_sizes[idx_b], method = "mixture"),
          error = function(e) list(pi1 = NA_real_)
        )
      } else {
        idx_b <- sample.int(length(p_values), replace = TRUE)
        boot_est <- tryCatch(
          estimate_pi1(p_values = p_values[idx_b], method = "storey"),
          error = function(e) list(pi1 = NA_real_)
        )
      }
      boot_pi1[b] <- boot_est$pi1
    }
    boot_pi1 <- boot_pi1[!is.na(boot_pi1)]

    alpha_ci <- 1 - conf_level
    ci_lower <- quantile(boot_pi1, probs = alpha_ci / 2, names = FALSE)
    ci_upper <- quantile(boot_pi1, probs = 1 - alpha_ci / 2, names = FALSE)

    gel_bopt <- result$global_el[result$method == "Bayes-Optimal"]
    gel_nhst <- result$global_el[result$method == "NHST"]
    pi1_grid <- result$pi1[result$method == "NHST"]
    diff_el <- gel_nhst - gel_bopt

    sign_changes <- which(diff(sign(diff_el)) != 0)
    if (length(sign_changes) > 0) {
      i <- sign_changes[1]
      pi1_star <- pi1_grid[i] +
        (pi1_grid[i + 1] - pi1_grid[i]) *
        (-diff_el[i]) / (diff_el[i + 1] - diff_el[i])
    } else {
      if (all(diff_el > 0)) {
        pi1_star <- min(pi1_grid)
      } else {
        pi1_star <- max(pi1_grid)
      }
    }

    p_above_star <- mean(boot_pi1 > pi1_star)

    recommendation <- if (p_above_star > 0.95) "use" else "do_not_use"

    attr(result, "pi1_estimate") <- list(
      pi1_hat    = pi1_hat,
      ci_lower   = ci_lower,
      ci_upper   = ci_upper,
      conf_level = conf_level,
      method     = est_method,
      boot_distribution = boot_pi1
    )
    attr(result, "crossover") <- list(
      pi1_star     = pi1_star,
      p_above_star = p_above_star
    )
    attr(result, "recommendation") <- recommendation
  }

  result
}

estimate_pi1 <- function(p_values = NULL, effect_sizes = NULL,
                          replication_rate = NULL,
                          method = "storey", lambda = 0.5) {
  method <- match.arg(method, c("storey", "mixture", "historical"))

  if (method == "storey") {
    if (is.null(p_values) || length(p_values) < 2)
      stop("p_values required for Storey's method (at least 2 values)")
    p_values <- p_values[!is.na(p_values)]
    m <- length(p_values)
    pi0_hat <- min(1, sum(p_values > lambda) / (m * (1 - lambda)))
    pi1_hat <- 1 - pi0_hat
    return(list(
      pi1 = pi1_hat, pi0 = pi0_hat,
      method = "storey",
      details = list(lambda = lambda, m = m,
                     n_above_lambda = sum(p_values > lambda))
    ))
  }

  if (method == "mixture") {
    if (is.null(effect_sizes) || length(effect_sizes) < 5)
      stop("effect_sizes required for mixture method (at least 5 values)")
    d <- effect_sizes[!is.na(effect_sizes)]
    n <- length(d)
    pi0 <- 0.5
    mu1 <- mean(d[abs(d) > median(abs(d))])
    sigma0 <- sd(d) * 0.5
    sigma1 <- sd(d)

    for (iter in 1:100) {
      lik0 <- pi0 * dnorm(d, 0, sigma0)
      lik1 <- (1 - pi0) * dnorm(d, mu1, sigma1)
      total <- lik0 + lik1
      total[total < 1e-300] <- 1e-300
      gamma0 <- lik0 / total

      pi0_new <- mean(gamma0)
      w1 <- 1 - gamma0
      sw1 <- sum(w1)
      if (sw1 > 1e-10) {
        mu1 <- sum(w1 * d) / sw1
        sigma1 <- sqrt(sum(w1 * (d - mu1)^2) / sw1)
      }
      sigma0_new <- sqrt(sum(gamma0 * d^2) / sum(gamma0))
      if (sigma0_new > 1e-10) sigma0 <- sigma0_new

      if (abs(pi0_new - pi0) < 1e-6) break
      pi0 <- pi0_new
    }
    pi0 <- min(max(pi0, 0), 1)
    return(list(
      pi1 = 1 - pi0, pi0 = pi0,
      method = "mixture",
      details = list(mu_null = 0, sigma_null = sigma0,
                     mu_nonnull = mu1, sigma_nonnull = sigma1,
                     iterations = iter)
    ))
  }

  if (method == "historical") {
    if (is.null(replication_rate) || replication_rate < 0 || replication_rate > 1)
      stop("replication_rate must be between 0 and 1")
    return(list(
      pi1 = replication_rate, pi0 = 1 - replication_rate,
      method = "historical",
      details = list(replication_rate = replication_rate,
                     note = "Lower bound: pi1 >= replication_rate")
    ))
  }
}

sequential_decision <- function(n_pilot = 5, n_confirm = 20, delta = 0.5,
                                screen_threshold = 0.80,
                                c_pilot = 1, c_confirm = 4, benefit = 20,
                                tau = 1.0, reps = 5000) {
  yc1 <- matrix(rnorm(reps * n_pilot, 0, 1), nrow = reps)
  yt1 <- matrix(rnorm(reps * n_pilot, delta, 1), nrow = reps)

  mc <- rowMeans(yc1); mt <- rowMeans(yt1)
  vc <- apply(yc1, 1, var); vt <- apply(yt1, 1, var)
  sp2 <- ((n_pilot - 1) * vc + (n_pilot - 1) * vt) / (2 * n_pilot - 2)
  se2 <- 2 * sp2 / n_pilot
  d1 <- mt - mc

  sigma2_post <- 1 / (1/tau^2 + 1/se2)
  mu_post <- sigma2_post * (d1 / se2)
  p_pos <- 1 - pnorm(0, mu_post, sqrt(sigma2_post))

  proceed <- p_pos > screen_threshold

  stage2_pos <- rep(FALSE, reps)
  for (j in which(proceed)) {
    yc2 <- rnorm(n_confirm, 0, 1)
    yt2 <- rnorm(n_confirm, delta, 1)
    tt <- t.test(yt2, yc2, var.equal = TRUE)
    stage2_pos[j] <- tt$p.value < 0.05 && (mean(yt2) - mean(yc2)) > 0
  }

  proceed_rate <- mean(proceed)
  discovery_rate <- mean(stage2_pos)
  expected_cost <- c_pilot + proceed_rate * c_confirm
  true_pos_rate <- if (delta > 0.05) discovery_rate else 0
  expected_utility <- benefit * true_pos_rate - expected_cost

  list(
    proceed_rate = proceed_rate,
    discovery_rate = discovery_rate,
    expected_cost = expected_cost,
    expected_utility = expected_utility,
    n_pilot = n_pilot, n_confirm = n_confirm,
    delta = delta, screen_threshold = screen_threshold
  )
}

pipeline_fdr <- function(t_star, tau, n1, delta, pi1,
                         alpha2 = 0.05, n2 = 20) {

  se1  <- sqrt(2 / n1)
  rho  <- tau / sqrt(tau^2 + se1^2)

  fpr1 <- 2 * pnorm(-qnorm(t_star) / rho)
  pow1 <- 1 - pnorm(qnorm(t_star) / rho - delta / se1)

  se2  <- sqrt(2 / n2)
  pow2 <- 1 - pnorm(qnorm(1 - alpha2 / 2) - delta / se2)

  num <- (1 - pi1) * fpr1 * alpha2
  den <- num + pi1 * pow1 * pow2

  fdr <- if (den < 1e-10) NA_real_ else num / den

  list(
    fdr_pipeline  = fdr,
    fpr_stage1    = fpr1,
    power_stage1  = pow1,
    power_stage2  = pow2,
    fpr_pipeline  = fpr1 * alpha2
  )
}
