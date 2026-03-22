bayes_decision <- function(y1, y2, n1 = NULL, n2 = NULL,
                           sd1 = NULL, sd2 = NULL,
                           tau = 1.0, c_fp = 1.0, c_i = 0.2,
                           summary = FALSE) {

  post <- bayes_posterior(y1, y2, n1, n2, sd1, sd2, tau, summary)

  tstat <- post$d_hat / post$se
  pval <- 2 * (1 - pt(abs(tstat), post$df))
  nhst <- if (pval < 0.05 && post$d_hat > 0) "positive"
          else if (pval < 0.05 && post$d_hat < 0) "negative"
          else "inconclusive"

  ci_low <- post$d_hat - qt(0.975, post$df) * post$se
  ci_high <- post$d_hat + qt(0.975, post$df) * post$se

  b95 <- if (post$p_positive > 0.95) "positive"
         else if (post$p_positive < 0.05) "negative"
         else "inconclusive"

  threshold <- 1 - c_i / c_fp
  bopt <- if (post$p_positive > threshold) "positive"
          else if (post$p_positive < (1 - threshold)) "negative"
          else "inconclusive"

  el_pos <- c_fp * (1 - post$p_positive)
  el_neg <- c_fp * post$p_positive
  el_inc <- c_i

  bf10 <- bayes_factor(post)
  bf_dec <- if (bf10 > 3 && post$d_hat > 0) "positive"
            else if (bf10 > 3 && post$d_hat < 0) "negative"
            else if (bf10 < 1/3) "null_support"
            else "inconclusive"

  structure(list(
    decision = bopt,
    nhst_decision = nhst,
    bayes95_decision = b95,
    bayesopt_decision = bopt,
    bf_decision = bf_dec,
    posterior = post,
    expected_losses = c(positive = el_pos, negative = el_neg, inconclusive = el_inc),
    threshold = threshold,
    pvalue = pval,
    ci_low = ci_low, ci_high = ci_high,
    bf10 = bf10,
    c_fp = c_fp, c_i = c_i
  ), class = "bayes_decision")
}

print.bayes_decision <- function(x, ...) {
  cat("Bayesian Decision-Theoretic Analysis\n")
  cat("=====================================\n")
  cat(sprintf("  Observed difference:  d = %.4f (SE = %.4f)\n", x$posterior$d_hat, x$posterior$se))
  cat(sprintf("  Sample sizes:         n1 = %d, n2 = %d\n", x$posterior$n1, x$posterior$n2))
  cat(sprintf("  Prior:                N(0, %.2f^2)\n", x$posterior$tau))
  cat("\n")
  cat(sprintf("  NHST p-value:         %.4f  -->  %s\n", x$pvalue, x$nhst_decision))
  cat(sprintf("  P(delta > 0 | data):  %.4f\n", x$posterior$p_positive))
  cat(sprintf("  Bayes Factor BF10:    %.3f\n", x$bf10))
  cat("\n")
  cat("  Decisions:\n")
  cat(sprintf("    NHST (alpha=0.05):        %s\n", x$nhst_decision))
  cat(sprintf("    Bayes-0.95:               %s\n", x$bayes95_decision))
  cat(sprintf("    Bayes-Optimal (t*=%.2f):  %s\n", x$threshold, x$bayesopt_decision))
  cat(sprintf("    Bayes Factor (BF>3):      %s\n", x$bf_decision))
  cat("\n")
  cat("  Expected losses:\n")
  cat(sprintf("    L(positive)     = %.4f\n", x$expected_losses["positive"]))
  cat(sprintf("    L(negative)     = %.4f\n", x$expected_losses["negative"]))
  cat(sprintf("    L(inconclusive) = %.4f\n", x$expected_losses["inconclusive"]))
  cat(sprintf("  --> Optimal action: %s\n", x$decision))
  invisible(x)
}

summary.bayes_decision <- function(object, ...) {
  cat("Bayesian Decision Summary\n")
  cat("-------------------------\n")
  cat(sprintf("  d = %.3f [95%% CI: %.3f, %.3f] [95%% CrI: %.3f, %.3f]\n",
              object$posterior$d_hat,
              object$ci_low, object$ci_high,
              object$posterior$cri_low, object$posterior$cri_high))
  cat(sprintf("  p = %.4f | P(d>0) = %.3f | BF10 = %.2f\n",
              object$pvalue, object$posterior$p_positive, object$bf10))
  cat(sprintf("  Loss: c_FP=%.1f, c_I=%.1f --> threshold=%.2f\n",
              object$c_fp, object$c_i, object$threshold))
  cat(sprintf("  NHST: %-13s | Bayes-Opt: %-13s | BF: %s\n",
              object$nhst_decision, object$bayesopt_decision, object$bf_decision))

  agree <- object$nhst_decision == object$bayesopt_decision
  if (!agree) {
    if (object$nhst_decision == "inconclusive" && object$bayesopt_decision != "inconclusive")
      cat("  ** RESCUED: NHST inconclusive, Bayes-Optimal gives directional decision **\n")
    else if (object$nhst_decision != "inconclusive" && object$bayesopt_decision == "inconclusive")
      cat("  ** LOST: NHST significant, Bayes-Optimal inconclusive (prior shrinkage) **\n")
    else
      cat("  ** Methods disagree **\n")
  }
  invisible(object)
}
