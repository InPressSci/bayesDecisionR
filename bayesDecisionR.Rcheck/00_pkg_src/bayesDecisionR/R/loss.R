expected_loss <- function(n, delta, c_fp = 1.0, c_i = 0.2,
                          tau = 1.0, reps = 5000,
                          model = "gaussian") {
  threshold <- 1 - c_i / c_fp

  yc <- switch(model,
    gaussian = matrix(rnorm(reps * n, 0, 1), nrow = reps),
    student_t = {
      sc <- sqrt((3 - 2) / 3)
      matrix(rt(reps * n, df = 3) * sc, nrow = reps)
    },
    heteroskedastic = matrix(rnorm(reps * n, 0, 1), nrow = reps),
    contaminated_normal = {
      u <- matrix(runif(reps * n), nrow = reps)
      z <- matrix(rnorm(reps * n, 0, 1), nrow = reps)
      z_infl <- matrix(rnorm(reps * n, 0, 3), nrow = reps)
      ifelse(u < 0.8, z, z_infl)
    },
    lognormal = {
      matrix(rlnorm(reps * n, meanlog = 0, sdlog = 0.5) -
               exp(0 + 0.5^2 / 2), nrow = reps)
    },
    zero_inflated = {
      u <- matrix(runif(reps * n), nrow = reps)
      z <- matrix(rnorm(reps * n, 0, 1), nrow = reps)
      ifelse(u < 0.3, 0, z)
    },
    stop("Unknown model: ", model)
  )

  yt <- switch(model,
    gaussian = matrix(rnorm(reps * n, delta, 1), nrow = reps),
    student_t = {
      sc <- sqrt((3 - 2) / 3)
      matrix(rt(reps * n, df = 3) * sc + delta, nrow = reps)
    },
    heteroskedastic = matrix(rnorm(reps * n, delta, 1.5), nrow = reps),
    contaminated_normal = {
      u <- matrix(runif(reps * n), nrow = reps)
      z <- matrix(rnorm(reps * n, delta, 1), nrow = reps)
      z_infl <- matrix(rnorm(reps * n, delta, 3), nrow = reps)
      ifelse(u < 0.8, z, z_infl)
    },
    lognormal = {
      matrix(rlnorm(reps * n, meanlog = 0, sdlog = 0.5) -
               exp(0 + 0.5^2 / 2) + delta, nrow = reps)
    },
    zero_inflated = {
      u <- matrix(runif(reps * n), nrow = reps)
      z <- matrix(rnorm(reps * n, delta, 1), nrow = reps)
      ifelse(u < 0.3, delta, z)
    },
    stop("Unknown model: ", model)
  )

  mc <- rowMeans(yc); mt <- rowMeans(yt)
  vc <- apply(yc, 1, var); vt <- apply(yt, 1, var)
  sp2 <- ((n - 1) * vc + (n - 1) * vt) / (2 * n - 2)
  se2 <- 2 * sp2 / n
  d <- mt - mc

  tstat <- d / sqrt(se2)
  pval <- 2 * (1 - pt(abs(tstat), df = 2 * n - 2))
  nhst <- ifelse(pval < 0.05 & d > 0, "positive",
                 ifelse(pval < 0.05 & d < 0, "negative", "inconclusive"))

  sigma2_post <- 1 / (1/tau^2 + 1/se2)
  mu_post <- sigma2_post * (d / se2)
  sigma_post <- sqrt(sigma2_post)
  p_pos <- 1 - pnorm(0, mu_post, sigma_post)

  b95 <- ifelse(p_pos > 0.95, "positive",
                ifelse(p_pos < 0.05, "negative", "inconclusive"))
  bopt <- ifelse(p_pos > threshold, "positive",
                 ifelse(p_pos < (1 - threshold), "negative", "inconclusive"))

  bf10 <- sqrt(se2 / (se2 + tau^2)) * exp(d^2 * tau^2 / (2 * se2 * (se2 + tau^2)))
  bf_dec <- ifelse(bf10 > 3 & d > 0, "positive",
                   ifelse(bf10 > 3 & d < 0, "negative",
                          ifelse(bf10 < 1/3, "null_support", "inconclusive")))

  rl <- function(dec) {
    loss <- rep(0, length(dec))
    if (delta > 0.05) {
      loss[dec == "negative"] <- c_fp
      loss[dec == "inconclusive"] <- c_i
      loss[dec == "null_support"] <- c_i
    } else {
      loss[dec == "positive"] <- c_fp
      loss[dec == "negative"] <- c_fp
    }
    loss
  }

  metrics <- function(dec, method_name) {
    loss <- rl(dec)
    if (delta > 0.05) {
      acc <- mean(dec == "positive")
      fnr <- mean(dec != "positive")
      fpr <- NA_real_
    } else {
      acc <- mean(dec == "inconclusive" | dec == "null_support")
      fnr <- NA_real_
      fpr <- mean(dec != "inconclusive" & dec != "null_support")
    }
    data.frame(
      method = method_name,
      expected_loss = mean(loss),
      accuracy = acc,
      false_positive_rate = fpr,
      false_negative_rate = fnr,
      inconclusive_rate = mean(dec == "inconclusive" | dec == "null_support"),
      stringsAsFactors = FALSE
    )
  }

  rbind(
    metrics(nhst, "NHST"),
    metrics(b95, "Bayes-0.95"),
    metrics(bopt, "Bayes-Optimal"),
    metrics(bf_dec, "Bayes-Factor")
  )
}

realized_loss <- function(decision, true_delta, c_fp = 1.0, c_i = 0.2) {
  ifelse(true_delta > 0.05,
         ifelse(decision == "positive", 0,
                ifelse(decision == "negative", c_fp, c_i)),
         ifelse(decision == "inconclusive" | decision == "null_support", 0, c_fp))
}

realized_loss_magnitude <- function(decision, true_delta,
                                    c_fp = 1.0, c_i = 0.2,
                                    magnitude = TRUE) {
  if (!magnitude) {
    return(realized_loss(decision, true_delta, c_fp, c_i))
  }
  scale <- pmax(1, abs(true_delta))
  if (true_delta > 0.05) {
    switch(decision,
      "positive" = 0,
      "negative" = c_fp * scale,
      c_i * scale
    )
  } else if (true_delta < -0.05) {
    switch(decision,
      "negative" = 0,
      "positive" = c_fp * scale,
      c_i * scale
    )
  } else {
    if (decision %in% c("inconclusive", "null_support")) 0 else c_fp
  }
}
