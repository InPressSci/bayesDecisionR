# bayesDecisionR 0.1.0

* Initial CRAN release.
* Core function `bayes_decision()` for four-method comparison
  (NHST, Bayes-0.95, Bayes-Optimal, Bayes Factor).
* `expected_loss()` for Monte Carlo expected loss estimation across six
  data-generating processes: Gaussian, Student-t(3), heteroskedastic,
  contaminated-normal, shifted log-normal, and zero-inflated.
* `calibrate_loss()` for loss-parameter grid search.
* `optimal_alpha()` for decision-theoretic frequentist rule.
* `base_rate_analysis()` for global expected loss vs P(H1).
* `estimate_pi1()` for base-rate estimation via Storey's method,
  effect-size mixture modelling (EM), or historical calibration.
* `sequential_decision()` for two-stage pilot-to-confirmatory pipelines
  with default screening threshold 0.80.
* `plot_decision_boundary()`, `plot_base_rate()`, `plot_loss_surface()`.
* `run_app()` for interactive Shiny web application with domain presets.
* Optional CPU parallelisation via `future`/`future.apply`.
* Optional GPU acceleration via `torch`.
* `check_system_capabilities()` for hardware diagnostics.
* 73 test blocks (161 assertions) across all distributional families.
