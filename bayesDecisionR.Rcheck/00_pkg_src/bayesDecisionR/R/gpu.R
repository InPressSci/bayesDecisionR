expected_loss_gpu <- function(n, delta, c_fp = 1.0, c_i = 0.2,
                              tau = 1.0, reps = 100000,
                              device = NULL) {

  if (!requireNamespace("torch", quietly = TRUE))
    stop("Install 'torch' package: install.packages('torch')")

  if (is.null(device)) {
    device <- if (torch::cuda_is_available()) "cuda" else "cpu"
  }

  dev <- torch::torch_device(device)
  threshold <- 1 - c_i / c_fp
  tau2 <- tau^2

  yc <- torch::torch_randn(c(reps, n), device = dev)
  yt <- torch::torch_randn(c(reps, n), device = dev) + delta

  mc <- yc$mean(dim = 2)
  mt <- yt$mean(dim = 2)
  d <- mt - mc

  vc <- ((yc - mc$unsqueeze(2))^2)$sum(dim = 2) / (n - 1)
  vt <- ((yt - mt$unsqueeze(2))^2)$sum(dim = 2) / (n - 1)
  sp2 <- ((n - 1) * vc + (n - 1) * vt) / (2 * n - 2)
  se2 <- 2 * sp2 / n

  tstat <- d / torch::torch_sqrt(se2)
  pval_approx <- 2 * (1 - torch::torch_sigmoid(torch::torch_abs(tstat) * 1.7))
  z_approx <- torch::torch_abs(tstat)
  pval_norm <- 2 * (1 - 0.5 * (1 + torch::torch_erf(z_approx / sqrt(2.0))))

  nhst_pos <- (pval_norm < 0.05) & (d > 0)
  nhst_neg <- (pval_norm < 0.05) & (d < 0)
  nhst_inc <- !(nhst_pos | nhst_neg)

  sigma2_post <- 1 / (1/tau2 + 1/se2)
  mu_post <- sigma2_post * (d / se2)
  sigma_post <- torch::torch_sqrt(sigma2_post)

  z_post <- mu_post / sigma_post
  p_pos <- 0.5 * (1 + torch::torch_erf(z_post / sqrt(2.0)))

  b95_pos <- p_pos > 0.95
  b95_neg <- p_pos < 0.05
  b95_inc <- !(b95_pos | b95_neg)

  bopt_pos <- p_pos > threshold
  bopt_neg <- p_pos < (1 - threshold)
  bopt_inc <- !(bopt_pos | bopt_neg)

  bf10 <- torch::torch_sqrt(se2 / (se2 + tau2)) *
    torch::torch_exp(d^2 * tau2 / (2 * se2 * (se2 + tau2)))
  bf_pos <- (bf10 > 3) & (d > 0)
  bf_neg <- (bf10 > 3) & (d < 0)
  bf_null <- bf10 < (1/3)
  bf_inc <- !(bf_pos | bf_neg | bf_null)

  is_effect <- delta > 0.05

  compute_loss <- function(pos, neg, inc, null_sup = NULL) {
    if (is_effect) {
      loss <- pos$to(dtype = torch::torch_float()) * 0 +
              neg$to(dtype = torch::torch_float()) * c_fp +
              inc$to(dtype = torch::torch_float()) * c_i
      if (!is.null(null_sup))
        loss <- loss + null_sup$to(dtype = torch::torch_float()) * c_i
    } else {
      loss <- inc$to(dtype = torch::torch_float()) * 0 +
              (pos | neg)$to(dtype = torch::torch_float()) * c_fp
      if (!is.null(null_sup))
        loss <- loss + null_sup$to(dtype = torch::torch_float()) * 0
    }
    loss
  }

  compute_metrics <- function(pos, neg, inc, method_name, null_sup = NULL) {
    n_total <- as.numeric(reps)
    loss <- compute_loss(pos, neg, inc, null_sup)
    el <- loss$mean()$item()

    if (is_effect) {
      acc <- pos$to(dtype = torch::torch_float())$mean()$item()
      fnr <- 1 - acc
      fpr <- NA_real_
      inc_rate <- inc$to(dtype = torch::torch_float())$mean()$item()
      if (!is.null(null_sup))
        inc_rate <- inc_rate + null_sup$to(dtype = torch::torch_float())$mean()$item()
    } else {
      inc_count <- inc$to(dtype = torch::torch_float())$mean()$item()
      if (!is.null(null_sup))
        inc_count <- inc_count + null_sup$to(dtype = torch::torch_float())$mean()$item()
      acc <- inc_count
      fnr <- NA_real_
      fpr <- 1 - acc
      inc_rate <- inc_count
    }

    data.frame(method = method_name, expected_loss = el,
               accuracy = acc, false_positive_rate = fpr,
               false_negative_rate = fnr, inconclusive_rate = inc_rate,
               stringsAsFactors = FALSE)
  }

  result <- rbind(
    compute_metrics(nhst_pos, nhst_neg, nhst_inc, "NHST"),
    compute_metrics(b95_pos, b95_neg, b95_inc, "Bayes-0.95"),
    compute_metrics(bopt_pos, bopt_neg, bopt_inc, "Bayes-Optimal"),
    compute_metrics(bf_pos, bf_neg, bf_inc, "Bayes-Factor", bf_null)
  )

  attr(result, "device") <- device
  attr(result, "reps") <- reps
  result
}

expected_loss_grid_gpu <- function(n = c(3, 5, 10),
                                   delta = c(0, 0.2, 0.5, 0.8),
                                   c_fp = 1.0, c_i = 0.2,
                                   tau = 1.0, reps = 100000,
                                   device = NULL) {
  results <- list()
  idx <- 1
  for (nv in n) {
    for (dv in delta) {
      el <- expected_loss_gpu(nv, dv, c_fp, c_i, tau, reps, device)
      el$n <- nv
      el$delta <- dv
      results[[idx]] <- el
      idx <- idx + 1
    }
  }
  do.call(rbind, results)
}
