## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## ----basic--------------------------------------------------------------------
library(bayesDecisionR)

set.seed(42)
y_treatment <- rnorm(8, mean = 0.6, sd = 1)
y_control   <- rnorm(8, mean = 0,   sd = 1)

result <- bayes_decision(y_treatment, y_control)
print(result)

## ----summary------------------------------------------------------------------
result2 <- bayes_decision(3.2, 2.5,
                          n1 = 6, n2 = 6,
                          sd1 = 1.1, sd2 = 0.9,
                          summary = TRUE)
summary(result2)

## ----loss---------------------------------------------------------------------
aggressive <- bayes_decision(y_treatment, y_control,
                             c_fp = 1.0, c_i = 0.5)
cat("Aggressive threshold:", aggressive$threshold, "\n")

conservative <- bayes_decision(y_treatment, y_control,
                               c_fp = 3.0, c_i = 0.1)
cat("Conservative threshold:", conservative$threshold, "\n")

## ----boundary, fig.width=7, fig.height=5--------------------------------------
plot_decision_boundary(c_fp = 1.0, c_i = 0.2)

## ----expected_loss------------------------------------------------------------
el <- expected_loss(n = 5, delta = 0.5, reps = 2000)
el[, c("method", "expected_loss", "accuracy", "inconclusive_rate")]

## ----alpha--------------------------------------------------------------------
oa <- optimal_alpha(n = 10, delta1 = 0.5, pi1 = 0.3)
cat(sprintf("Standard alpha=0.05: EL = %.4f\n", oa$expected_loss_005))
cat(sprintf("Optimal alpha=%.4f: EL = %.4f\n", oa$alpha_opt, oa$expected_loss_opt))

## ----system, eval=FALSE-------------------------------------------------------
# check_system_capabilities()
# 
# set_parallel(workers = 4)
# results <- expected_loss_grid(n = c(3, 5, 10),
#                               delta = c(0, 0.2, 0.5, 0.8),
#                               reps = 10000)
# 
# results_gpu <- expected_loss_gpu(n = 5, delta = 0.5,
#                                  reps = 1000000)

