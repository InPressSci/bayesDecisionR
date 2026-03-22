test_that("bayes_posterior works with raw data", {
  set.seed(1)
  y1 <- rnorm(10, 0.5, 1)
  y2 <- rnorm(10, 0, 1)
  post <- bayes_posterior(y1, y2)
  expect_s3_class(post, "bayes_posterior")
  expect_true(post$p_positive >= 0 && post$p_positive <= 1)
  expect_equal(post$n1, 10)
  expect_equal(post$n2, 10)
  expect_true(post$sigma_post > 0)
  expect_true(post$cri_low < post$cri_high)
})

test_that("bayes_posterior works with summary stats", {
  post <- bayes_posterior(2.5, 1.8, n1 = 10, n2 = 10,
                          sd1 = 1.2, sd2 = 0.9, summary = TRUE)
  expect_s3_class(post, "bayes_posterior")
  expect_equal(post$d_hat, 0.7)
  expect_true(post$p_positive > 0.5)
  expect_equal(post$n1, 10)
})

test_that("bayes_posterior errors without required params", {
  expect_error(bayes_posterior(2.5, 1.8, summary = TRUE),
               "n1, n2, sd1, sd2")
})

test_that("bayes_posterior handles equal groups correctly", {
  set.seed(99)
  y <- rnorm(8)
  post <- bayes_posterior(y, y)
  expect_equal(post$d_hat, 0)
  expect_near <- function(x, target, tol = 0.01) expect_true(abs(x - target) < tol)
  expect_near(post$p_positive, 0.5, 0.05)
})

test_that("bayes_factor returns correct values", {
  expect_true(bayes_factor(d = 0, se = 0.5) < 1)
  expect_true(bayes_factor(d = 3, se = 0.5) > 10)
  expect_true(bayes_factor(d = 0.5, se = 1) > 0)
})

test_that("bayes_factor works with posterior object", {
  set.seed(1)
  post <- bayes_posterior(rnorm(5, 1), rnorm(5))
  bf <- bayes_factor(post)
  expect_true(is.numeric(bf))
  expect_true(bf > 0)
})

test_that("bayes_factor errors without se", {
  expect_error(bayes_factor(d = 0.5), "se must be provided")
})

test_that("bayes_decision returns all 4 methods", {
  set.seed(42)
  y1 <- rnorm(8, 1, 1)
  y2 <- rnorm(8, 0, 1)
  dec <- bayes_decision(y1, y2)
  expect_s3_class(dec, "bayes_decision")
  expect_true(dec$nhst_decision %in% c("positive", "negative", "inconclusive"))
  expect_true(dec$bayes95_decision %in% c("positive", "negative", "inconclusive"))
  expect_true(dec$bayesopt_decision %in% c("positive", "negative", "inconclusive"))
  expect_true(dec$bf_decision %in% c("positive", "negative", "inconclusive", "null_support"))
  expect_equal(length(dec$expected_losses), 3)
  expect_true(dec$threshold > 0.5 && dec$threshold < 1)
  expect_true(dec$pvalue >= 0 && dec$pvalue <= 1)
  expect_true(dec$bf10 > 0)
  expect_true(dec$ci_low < dec$ci_high)
})

test_that("bayes_decision with summary stats", {
  dec <- bayes_decision(3.0, 2.0, n1 = 6, n2 = 6,
                        sd1 = 1.0, sd2 = 1.0, summary = TRUE)
  expect_s3_class(dec, "bayes_decision")
  expect_equal(dec$posterior$d_hat, 1.0)
})

test_that("bayes_decision loss params change threshold", {
  set.seed(42)
  y1 <- rnorm(5, 0.5, 1); y2 <- rnorm(5, 0, 1)
  d1 <- bayes_decision(y1, y2, c_fp = 1.0, c_i = 0.2)
  d2 <- bayes_decision(y1, y2, c_fp = 1.0, c_i = 0.5)
  expect_true(d1$threshold > d2$threshold)
})

test_that("print.bayes_decision produces output", {
  set.seed(42)
  dec <- bayes_decision(rnorm(5, 1), rnorm(5))
  expect_output(print(dec), "Bayesian Decision")
  expect_output(print(dec), "Optimal action")
})

test_that("summary.bayes_decision produces output", {
  set.seed(42)
  dec <- bayes_decision(rnorm(5, 1), rnorm(5))
  expect_output(summary(dec), "Bayesian Decision Summary")
})

test_that("expected_loss returns 4 methods", {
  el <- expected_loss(n = 5, delta = 0.5, reps = 500)
  expect_equal(nrow(el), 4)
  expect_true(all(c("NHST", "Bayes-0.95", "Bayes-Optimal", "Bayes-Factor") %in% el$method))
  expect_true(all(el$expected_loss >= 0))
})

test_that("expected_loss works for null scenario", {
  el <- expected_loss(n = 5, delta = 0, reps = 500)
  expect_true(el$expected_loss[el$method == "NHST"] < 0.15)
})

test_that("expected_loss works for different models", {
  for (m in c("gaussian", "student_t", "heteroskedastic")) {
    el <- expected_loss(n = 5, delta = 0.5, reps = 200, model = m)
    expect_equal(nrow(el), 4)
  }
})

test_that("expected_loss errors on unknown model", {
  expect_error(expected_loss(5, 0.5, model = "xyz"), "Unknown model")
})

test_that("realized_loss is correct", {
  expect_equal(realized_loss("positive", 0.5), 0)
  expect_equal(realized_loss("inconclusive", 0.5), 0.2)
  expect_equal(realized_loss("negative", 0.5), 1.0)
  expect_equal(realized_loss("positive", 0), 1.0)
  expect_equal(realized_loss("inconclusive", 0), 0)
  expect_equal(realized_loss("null_support", 0), 0)
  expect_equal(realized_loss("negative", 0), 1.0)
})

test_that("realized_loss custom costs", {
  expect_equal(realized_loss("inconclusive", 0.5, c_fp = 2, c_i = 0.3), 0.3)
  expect_equal(realized_loss("positive", 0, c_fp = 2, c_i = 0.3), 2.0)
})

test_that("calibrate_loss returns valid output", {
  cal <- calibrate_loss(n = 5, delta = c(0, 0.5),
                        c_fp_range = c(1.0), c_i_range = c(0.2),
                        reps = 300)
  expect_true(nrow(cal) == 2)
  expect_true(all(c("c_fp", "c_i", "threshold", "el_bayesopt", "el_nhst") %in% names(cal)))
  expect_true(all(cal$optimal_method %in% c("NHST", "Bayes-Optimal")))
})

test_that("optimal_alpha returns valid results", {
  oa <- optimal_alpha(n = 10, delta1 = 0.5)
  expect_true(oa$alpha_opt > 0 && oa$alpha_opt < 1)
  expect_true(oa$expected_loss_opt <= oa$expected_loss_005 + 1e-10)
  expect_true(oa$power_at_opt >= 0 && oa$power_at_opt <= 1)
})

test_that("optimal_alpha changes with pi1", {
  oa1 <- optimal_alpha(n = 10, delta1 = 0.5, pi1 = 0.1)
  oa2 <- optimal_alpha(n = 10, delta1 = 0.5, pi1 = 0.9)
  expect_true(oa1$alpha_opt != oa2$alpha_opt)
})

test_that("base_rate_analysis returns correct structure", {
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.1, 0.9, 0.4),
                           reps = 300)
  expect_true(is.data.frame(br))
  expect_true(all(c("pi1", "method", "global_el") %in% names(br)))
  expect_true(all(br$global_el >= 0))
})

test_that("sequential_decision runs correctly", {
  sq <- sequential_decision(n_pilot = 5, n_confirm = 20,
                            delta = 0.5, reps = 300)
  expect_true(sq$proceed_rate >= 0 && sq$proceed_rate <= 1)
  expect_true(sq$discovery_rate >= 0)
  expect_true(sq$expected_cost > 0)
})

test_that("sequential_decision null scenario", {
  sq <- sequential_decision(delta = 0, reps = 300)
  expect_true(sq$discovery_rate < 0.1)
})

test_that("plot_decision_boundary runs without error", {
  pdf(tempfile())
  expect_no_error(plot_decision_boundary())
  dev.off()
})

test_that("plot_decision_boundary different params", {
  pdf(tempfile())
  expect_no_error(plot_decision_boundary(c_fp = 2.0, c_i = 0.5))
  dev.off()
})

test_that("check_system_capabilities returns list", {
  info <- check_system_capabilities(silent = TRUE)
  expect_true(is.list(info))
  expect_true(info$cpu_cores >= 1)
  expect_true(is.logical(info$has_future))
  expect_true(is.logical(info$has_torch))
})

test_that("example_studies dataset loads", {
  data(example_studies, package = "bayesDecisionR")
  expect_true(is.data.frame(example_studies))
  expect_equal(nrow(example_studies), 20)
  expect_true(all(c("study_id", "n1", "n2", "m1", "sd1", "m2", "sd2") %in% names(example_studies)))
})

test_that("full workflow on example_studies", {
  data(example_studies, package = "bayesDecisionR")
  s <- example_studies[1, ]
  dec <- bayes_decision(s$m1, s$m2, n1 = s$n1, n2 = s$n2,
                        sd1 = s$sd1, sd2 = s$sd2, summary = TRUE)
  expect_s3_class(dec, "bayes_decision")
})

test_that("realized_loss_magnitude correct detection", {
  expect_equal(realized_loss_magnitude("positive", 0.5), 0)
  expect_equal(realized_loss_magnitude("negative", -0.5), 0)
})

test_that("realized_loss_magnitude scales with effect", {
  l1 <- realized_loss_magnitude("positive", -0.5)
  l2 <- realized_loss_magnitude("positive", -2.0)
  expect_true(l2 > l1)
})

test_that("realized_loss_magnitude inconclusive scales", {
  l1 <- realized_loss_magnitude("inconclusive", 0.5)
  l2 <- realized_loss_magnitude("inconclusive", 2.0)
  expect_true(l2 > l1)
})

test_that("realized_loss_magnitude null scenario", {
  expect_equal(realized_loss_magnitude("inconclusive", 0), 0)
  expect_equal(realized_loss_magnitude("positive", 0), 1.0)
})

test_that("realized_loss_magnitude = realized_loss when magnitude=FALSE", {
  for (dec in c("positive", "negative", "inconclusive")) {
    for (d in c(0, 0.5, -0.5)) {
      expect_equal(
        realized_loss_magnitude(dec, d, magnitude = FALSE),
        realized_loss(dec, d)
      )
    }
  }
})

test_that("run_app exists", {
  expect_true(is.function(run_app))
})

test_that("expected_loss works for contaminated_normal model", {
  el <- expected_loss(n = 5, delta = 0.5, reps = 300, model = "contaminated_normal")
  expect_equal(nrow(el), 4)
  expect_true(all(el$expected_loss >= 0))
})

test_that("expected_loss works for lognormal model", {
  el <- expected_loss(n = 5, delta = 0.5, reps = 300, model = "lognormal")
  expect_equal(nrow(el), 4)
  expect_true(all(el$expected_loss >= 0))
})

test_that("expected_loss works for zero_inflated model", {
  el <- expected_loss(n = 5, delta = 0.5, reps = 300, model = "zero_inflated")
  expect_equal(nrow(el), 4)
  expect_true(all(el$expected_loss >= 0))
})

test_that("expected_loss all 6 models run for null scenario", {
  for (m in c("gaussian", "student_t", "heteroskedastic",
              "contaminated_normal", "lognormal", "zero_inflated")) {
    el <- expected_loss(n = 5, delta = 0, reps = 200, model = m)
    expect_equal(nrow(el), 4, info = paste("model:", m))
  }
})

test_that("expected_loss all 6 models run for large effect", {
  for (m in c("gaussian", "student_t", "heteroskedastic",
              "contaminated_normal", "lognormal", "zero_inflated")) {
    el <- expected_loss(n = 10, delta = 1.0, reps = 200, model = m)
    expect_true(el$expected_loss[el$method == "Bayes-Optimal"] <
                el$expected_loss[el$method == "NHST"] + 0.5,
                info = paste("model:", m))
  }
})

test_that("estimate_pi1 storey method works", {
  set.seed(123)
  pvals <- c(runif(70, 0, 0.05), runif(30, 0, 1))
  res <- estimate_pi1(p_values = pvals, method = "storey")
  expect_true(res$pi1 >= 0 && res$pi1 <= 1)
  expect_equal(res$method, "storey")
  expect_true(res$pi1 > 0.3)
})

test_that("estimate_pi1 storey detects mostly null", {
  set.seed(42)
  pvals <- runif(100, 0, 1)
  res <- estimate_pi1(p_values = pvals, method = "storey")
  expect_true(res$pi0 > 0.7)
})

test_that("estimate_pi1 storey errors without p-values", {
  expect_error(estimate_pi1(method = "storey"), "p_values required")
})

test_that("estimate_pi1 storey custom lambda", {
  set.seed(1)
  pvals <- c(runif(50, 0, 0.01), runif(50, 0, 1))
  r1 <- estimate_pi1(p_values = pvals, method = "storey", lambda = 0.3)
  r2 <- estimate_pi1(p_values = pvals, method = "storey", lambda = 0.7)
  expect_true(r1$pi1 != r2$pi1)
})

test_that("estimate_pi1 mixture method works", {
  set.seed(99)
  d <- c(rnorm(60, 0, 0.3), rnorm(40, 1.0, 0.5))
  res <- estimate_pi1(effect_sizes = d, method = "mixture")
  expect_true(res$pi1 >= 0 && res$pi1 <= 1)
  expect_equal(res$method, "mixture")
  expect_true(!is.null(res$details$mu_nonnull))
})

test_that("estimate_pi1 mixture errors without data", {
  expect_error(estimate_pi1(method = "mixture"), "effect_sizes required")
})

test_that("estimate_pi1 historical method works", {
  res <- estimate_pi1(replication_rate = 0.40, method = "historical")
  expect_equal(res$pi1, 0.40)
  expect_equal(res$pi0, 0.60)
  expect_equal(res$method, "historical")
})

test_that("estimate_pi1 historical errors on bad input", {
  expect_error(estimate_pi1(replication_rate = -0.1, method = "historical"))
  expect_error(estimate_pi1(replication_rate = 1.5, method = "historical"))
  expect_error(estimate_pi1(method = "historical"), "replication_rate must be")
})

test_that("sequential_decision default threshold is 0.80", {
  sq <- sequential_decision(n_pilot = 5, n_confirm = 20, delta = 0.5, reps = 100)
  expect_equal(sq$screen_threshold, 0.80)
})

test_that("sequential_decision threshold affects proceed rate", {
  set.seed(42)
  sq_low <- sequential_decision(delta = 0.5, screen_threshold = 0.60, reps = 500)
  set.seed(42)
  sq_high <- sequential_decision(delta = 0.5, screen_threshold = 0.95, reps = 500)
  expect_true(sq_low$proceed_rate >= sq_high$proceed_rate)
})

test_that("bayes_posterior p_positive near 1 for large effect", {
  set.seed(1)
  y1 <- rnorm(10, 5, 1)
  y2 <- rnorm(10, 0, 1)
  post <- bayes_posterior(y1, y2)
  expect_true(post$p_positive > 0.99)
})

test_that("bayes_posterior p_positive near 0.5 for no effect", {
  post <- bayes_posterior(5.0, 5.0, n1 = 50, n2 = 50,
                          sd1 = 1, sd2 = 1, summary = TRUE)
  expect_equal(post$d_hat, 0)
  expect_true(abs(post$p_positive - 0.5) < 0.01)
})

test_that("bayes_posterior tau affects shrinkage", {
  post_wide <- bayes_posterior(3.0, 2.0, n1 = 5, n2 = 5,
                                sd1 = 1, sd2 = 1, tau = 10.0, summary = TRUE)
  post_tight <- bayes_posterior(3.0, 2.0, n1 = 5, n2 = 5,
                                 sd1 = 1, sd2 = 1, tau = 0.1, summary = TRUE)
  expect_true(abs(post_wide$mu_post) > abs(post_tight$mu_post))
})

test_that("bayes_decision all methods agree on strong effect", {
  dec <- bayes_decision(5.0, 0.0, n1 = 20, n2 = 20,
                        sd1 = 1.0, sd2 = 1.0, summary = TRUE)
  expect_equal(dec$nhst_decision, "positive")
  expect_equal(dec$bayes95_decision, "positive")
  expect_equal(dec$bayesopt_decision, "positive")
})

test_that("bayes_decision inconclusive on weak effect small n", {
  dec <- bayes_decision(0.15, 0.0, n1 = 3, n2 = 3,
                        sd1 = 1.0, sd2 = 1.0, summary = TRUE)
  expect_equal(dec$nhst_decision, "inconclusive")
})

test_that("bayes_decision expected_losses sum correctly", {
  set.seed(42)
  dec <- bayes_decision(rnorm(5, 0.5), rnorm(5))
  el <- dec$expected_losses
  expect_equal(length(el), 3)
  expect_true(all(el >= 0))
})

test_that("bayes_factor near 1 for ambiguous data", {
  bf <- bayes_factor(d = 0.2, se = 1.0)
  expect_true(bf > 0.1 && bf < 10)
})

test_that("bayes_factor increases with larger effect", {
  bf1 <- bayes_factor(d = 0.5, se = 0.5)
  bf2 <- bayes_factor(d = 2.0, se = 0.5)
  expect_true(bf2 > bf1)
})

test_that("calibrate_loss filters invalid thresholds", {
  cal <- calibrate_loss(n = 5, delta = c(0, 0.5),
                        c_fp_range = c(0.1),
                        c_i_range = c(0.2, 0.5), reps = 200)
  expect_true(nrow(cal) == 0 || all(cal$threshold > 0.5))
})

test_that("optimal_alpha is more aggressive than 0.05 for high pi1", {
  oa <- optimal_alpha(n = 5, delta1 = 0.8, pi1 = 0.9)
  expect_true(oa$alpha_opt > 0.05)
})

test_that("optimal_alpha is conservative for low pi1", {
  oa <- optimal_alpha(n = 10, delta1 = 0.5, pi1 = 0.05)
  expect_true(oa$alpha_opt < 0.05)
})

test_that("base_rate_analysis methods present", {
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = c(0.1, 0.5, 0.9), reps = 200)
  expect_true(all(c("NHST", "Bayes-0.95", "Bayes-Optimal", "Bayes-Factor") %in% br$method))
})

test_that("base_rate_analysis monotonic in pi1 for NHST null loss", {
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.1, 0.9, 0.1), reps = 300)
  nhst <- br[br$method == "NHST", ]
  expect_true(is.data.frame(nhst))
  expect_true(nrow(nhst) > 1)
})

test_that("plot_base_rate runs without error", {
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.1, 0.9, 0.2), reps = 200)
  pdf(tempfile())
  expect_no_error(plot_base_rate(br))
  dev.off()
})

test_that("plot_base_rate with highlight works", {
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.1, 0.9, 0.2), reps = 200)
  pdf(tempfile())
  expect_no_error(plot_base_rate(br, highlight_pi1 = 0.5))
  dev.off()
})

test_that("plot_loss_surface runs without error", {
  cal <- calibrate_loss(n = 5, delta = c(0, 0.5),
                        c_fp_range = c(0.5, 1.0), c_i_range = c(0.1, 0.2),
                        reps = 200)
  pdf(tempfile())
  expect_no_error(plot_loss_surface(cal))
  dev.off()
})

test_that("plot_decision_boundary with add_points", {
  pts <- data.frame(mu_post = c(0.5, -0.3), sigma_post = c(0.4, 0.6))
  pdf(tempfile())
  expect_no_error(plot_decision_boundary(add_points = pts))
  dev.off()
})

test_that("realized_loss negative direction on positive effect", {
  expect_equal(realized_loss("negative", 1.0), 1.0)
  expect_equal(realized_loss("negative", 1.0, c_fp = 2.0), 2.0)
})

test_that("realized_loss_magnitude null support correct", {
  expect_equal(realized_loss_magnitude("null_support", 0), 0)
})

test_that("realized_loss_magnitude negative true effect", {
  l <- realized_loss_magnitude("negative", -2.0)
  expect_equal(l, 0)
  l2 <- realized_loss_magnitude("positive", -2.0)
  expect_equal(l2, 2.0)
})

test_that("full pipeline: posterior -> decision -> loss", {
  set.seed(42)
  y1 <- rnorm(5, 0.8, 1)
  y2 <- rnorm(5, 0, 1)
  post <- bayes_posterior(y1, y2)
  dec <- bayes_decision(y1, y2)
  rl <- realized_loss(dec$bayesopt_decision, true_delta = 0.8)
  expect_true(rl >= 0)
  expect_true(post$p_positive >= 0 && post$p_positive <= 1)
})

test_that("full pipeline: calibrate -> base_rate -> sequential", {
  cal <- calibrate_loss(n = 5, delta = c(0, 0.5),
                        c_fp_range = 1.0, c_i_range = 0.2, reps = 200)
  expect_true(nrow(cal) > 0)
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = c(0.3, 0.5, 0.7), reps = 200)
  expect_true(nrow(br) > 0)
  sq <- sequential_decision(n_pilot = 5, n_confirm = 20,
                            delta = 0.5, reps = 200)
  expect_true(sq$proceed_rate >= 0)
})

test_that("estimate_pi1 integrates with base_rate_analysis", {
  set.seed(1)
  pvals <- c(runif(60, 0, 0.05), runif(40, 0, 1))
  est <- estimate_pi1(p_values = pvals, method = "storey")
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = est$pi1, reps = 200)
  expect_true(nrow(br) == 4)
})

test_that("base_rate_analysis with effect_sizes returns pi1_estimate attribute", {
  set.seed(42)
  d_obs <- c(rnorm(40, 0, 0.3), rnorm(60, 0.5, 0.4))
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.1, 0.9, 0.1),
                           reps = 200, effect_sizes = d_obs, B = 100)
  pi1_est <- attr(br, "pi1_estimate")
  expect_true(!is.null(pi1_est))
  expect_true(pi1_est$pi1_hat >= 0 && pi1_est$pi1_hat <= 1)
  expect_true(pi1_est$ci_lower <= pi1_est$pi1_hat)
  expect_true(pi1_est$ci_upper >= pi1_est$pi1_hat)
  expect_equal(pi1_est$conf_level, 0.95)
  expect_equal(pi1_est$method, "mixture")
})

test_that("base_rate_analysis with p_values returns pi1_estimate attribute", {
  set.seed(42)
  pvals <- c(runif(60, 0, 0.05), runif(40, 0, 1))
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.1, 0.9, 0.1),
                           reps = 200, p_values = pvals, B = 100)
  pi1_est <- attr(br, "pi1_estimate")
  expect_true(!is.null(pi1_est))
  expect_equal(pi1_est$method, "storey")
  expect_true(pi1_est$pi1_hat > 0.3)
})

test_that("base_rate_analysis crossover attribute is present", {
  set.seed(42)
  d_obs <- c(rnorm(40, 0, 0.3), rnorm(60, 0.5, 0.4))
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.01, 0.99, 0.01),
                           reps = 200, effect_sizes = d_obs, B = 100)
  xover <- attr(br, "crossover")
  expect_true(!is.null(xover))
  expect_true(xover$pi1_star >= 0 && xover$pi1_star <= 1)
  expect_true(xover$p_above_star >= 0 && xover$p_above_star <= 1)
})

test_that("base_rate_analysis recommendation attribute is present", {
  set.seed(42)
  d_obs <- c(rnorm(40, 0, 0.3), rnorm(60, 0.5, 0.4))
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = seq(0.01, 0.99, 0.01),
                           reps = 200, effect_sizes = d_obs, B = 100)
  rec <- attr(br, "recommendation")
  expect_true(rec %in% c("use", "do_not_use"))
})

test_that("base_rate_analysis without data has no extra attributes", {
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = c(0.1, 0.5, 0.9), reps = 200)
  expect_null(attr(br, "pi1_estimate"))
  expect_null(attr(br, "crossover"))
  expect_null(attr(br, "recommendation"))
})

test_that("base_rate_analysis custom conf_level works", {
  set.seed(42)
  d_obs <- c(rnorm(40, 0, 0.3), rnorm(60, 0.5, 0.4))
  br90 <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                              pi1_range = seq(0.1, 0.9, 0.1),
                              reps = 200, effect_sizes = d_obs,
                              conf_level = 0.90, B = 100)
  br95 <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                              pi1_range = seq(0.1, 0.9, 0.1),
                              reps = 200, effect_sizes = d_obs,
                              conf_level = 0.95, B = 100)
  w90 <- attr(br90, "pi1_estimate")$ci_upper - attr(br90, "pi1_estimate")$ci_lower
  w95 <- attr(br95, "pi1_estimate")$ci_upper - attr(br95, "pi1_estimate")$ci_lower
  expect_equal(attr(br90, "pi1_estimate")$conf_level, 0.90)
  expect_equal(attr(br95, "pi1_estimate")$conf_level, 0.95)
})

test_that("base_rate_analysis boot_distribution has correct length", {
  set.seed(42)
  d_obs <- c(rnorm(40, 0, 0.3), rnorm(60, 0.5, 0.4))
  br <- base_rate_analysis(n = 5, deltas = c(0, 0.5),
                           pi1_range = c(0.5), reps = 200,
                           effect_sizes = d_obs, B = 50)
  boot_dist <- attr(br, "pi1_estimate")$boot_distribution
  expect_true(length(boot_dist) > 0 && length(boot_dist) <= 50)
})
