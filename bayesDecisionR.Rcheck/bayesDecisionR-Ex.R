pkgname <- "bayesDecisionR"
source(file.path(R.home("share"), "R", "examples-header.R"))
options(warn = 1)
base::assign(".ExTimings", "bayesDecisionR-Ex.timings", pos = 'CheckExEnv')
base::cat("name\tuser\tsystem\telapsed\n", file=base::get(".ExTimings", pos = 'CheckExEnv'))
base::assign(".format_ptime",
function(x) {
  if(!is.na(x[4L])) x[1L] <- x[1L] + x[4L]
  if(!is.na(x[5L])) x[2L] <- x[2L] + x[5L]
  options(OutDec = '.')
  format(x[1L:3L], digits = 7L)
},
pos = 'CheckExEnv')

### * </HEADER>
library('bayesDecisionR')

base::assign(".oldSearch", base::search(), pos = 'CheckExEnv')
base::assign(".old_wd", base::getwd(), pos = 'CheckExEnv')
cleanEx()
nameEx("base_rate_analysis")
### * base_rate_analysis

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: base_rate_analysis
### Title: Base Rate Analysis: Global Expected Loss vs P(H1)
### Aliases: base_rate_analysis

### ** Examples

# Without observed data (backward compatible)
br <- base_rate_analysis(n = 5, deltas = c(0, 0.5), reps = 1000)
head(br)

# With observed effect sizes
set.seed(42)
d_obs <- c(rnorm(40, 0, 0.3), rnorm(60, 0.5, 0.4))
br2 <- base_rate_analysis(n = 5, deltas = c(0, 0.5), reps = 1000,
                           effect_sizes = d_obs)
attr(br2, "pi1_estimate")
attr(br2, "crossover")




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("base_rate_analysis", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("bayes_decision")
### * bayes_decision

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: bayes_decision
### Title: Bayesian Decision Rule for Two-Group Comparison
### Aliases: bayes_decision

### ** Examples

set.seed(42)
y_trt <- rnorm(5, mean = 0.8, sd = 1)
y_ctl <- rnorm(5, mean = 0, sd = 1)
result <- bayes_decision(y_trt, y_ctl)
print(result)
summary(result)

# From summary statistics
bayes_decision(3.2, 2.1, n1 = 8, n2 = 8, sd1 = 1.5, sd2 = 1.3, summary = TRUE)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("bayes_decision", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("bayes_factor")
### * bayes_factor

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: bayes_factor
### Title: Bayes Factor for Two-Group Comparison
### Aliases: bayes_factor

### ** Examples

bayes_factor(d = 0.8, se = 0.5)
bayes_factor(d = 0.1, se = 0.5)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("bayes_factor", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("bayes_posterior")
### * bayes_posterior

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: bayes_posterior
### Title: Bayesian Conjugate Posterior for Two-Group Comparison
### Aliases: bayes_posterior

### ** Examples

# From raw data
set.seed(42)
y_treatment <- rnorm(8, mean = 0.5, sd = 1)
y_control <- rnorm(8, mean = 0, sd = 1)
bayes_posterior(y_treatment, y_control)

# From summary statistics
bayes_posterior(2.5, 1.8, n1 = 10, n2 = 10, sd1 = 1.2, sd2 = 0.9, summary = TRUE)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("bayes_posterior", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("calibrate_loss")
### * calibrate_loss

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: calibrate_loss
### Title: Calibrate Loss Function Parameters
### Aliases: calibrate_loss

### ** Examples

# Quick calibration (analytic)
cal <- calibrate_loss(n = 5, delta = c(0, 0.5),
                      c_fp_range = c(0.5, 1.0, 2.0),
                      c_i_range = c(0.1, 0.2, 0.5), reps = 1000)
head(cal)

# Monte Carlo calibration (recommended for non-Gaussian data)
cal_mc <- calibrate_loss(n = 5, delta = c(0, 0.5),
                         c_fp_range = c(1.0), c_i_range = c(0.2),
                         reps = 2000, simulate = TRUE)
head(cal_mc)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("calibrate_loss", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("calibrate_loss_parallel")
### * calibrate_loss_parallel

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: calibrate_loss_parallel
### Title: Parallel Loss Calibration
### Aliases: calibrate_loss_parallel

### ** Examples

## Not run: 
##D set_parallel(workers = 8)
##D cal <- calibrate_loss_parallel(n = c(3, 5, 10), delta = c(0, 0.2, 0.5, 0.8))
## End(Not run)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("calibrate_loss_parallel", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("check_system_capabilities")
### * check_system_capabilities

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: check_system_capabilities
### Title: Check System Capabilities
### Aliases: check_system_capabilities

### ** Examples

info <- check_system_capabilities()




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("check_system_capabilities", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("estimate_pi1")
### * estimate_pi1

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: estimate_pi1
### Title: Estimate the Base Rate of True Effects
### Aliases: estimate_pi1

### ** Examples

# Storey's method from a vector of p-values
pvals <- c(runif(80, 0, 0.05), runif(20, 0, 1))
estimate_pi1(p_values = pvals, method = "storey")

# Historical calibration
estimate_pi1(replication_rate = 0.40, method = "historical")




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("estimate_pi1", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("example_studies")
### * example_studies

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: example_studies
### Title: Example Small-Sample Studies
### Aliases: example_studies
### Keywords: datasets

### ** Examples

data(example_studies)
head(example_studies)

# Analyse first study
s <- example_studies[1, ]
result <- bayes_decision(s$m1, s$m2, n1 = s$n1, n2 = s$n2,
                         sd1 = s$sd1, sd2 = s$sd2, summary = TRUE)
print(result)



base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("example_studies", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("expected_loss")
### * expected_loss

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: expected_loss
### Title: Compute Expected Loss for a Decision Rule
### Aliases: expected_loss

### ** Examples

expected_loss(n = 5, delta = 0.5)
expected_loss(n = 10, delta = 0.8, c_fp = 1.0, c_i = 0.5)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("expected_loss", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("expected_loss_gpu")
### * expected_loss_gpu

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: expected_loss_gpu
### Title: GPU-Accelerated Expected Loss Computation
### Aliases: expected_loss_gpu

### ** Examples

## Not run: 
##D # GPU (if available)
##D expected_loss_gpu(n = 5, delta = 0.5, reps = 1e6)
##D 
##D # CPU tensor backend (faster than base R for large reps)
##D expected_loss_gpu(n = 5, delta = 0.5, reps = 1e5, device = "cpu")
## End(Not run)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("expected_loss_gpu", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("expected_loss_grid")
### * expected_loss_grid

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: expected_loss_grid
### Title: Parallel Expected Loss Computation
### Aliases: expected_loss_grid

### ** Examples

## Not run: 
##D set_parallel(workers = 4)
##D results <- expected_loss_grid(n = c(3, 5, 10), delta = c(0, 0.2, 0.5, 0.8))
## End(Not run)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("expected_loss_grid", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("expected_loss_grid_gpu")
### * expected_loss_grid_gpu

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: expected_loss_grid_gpu
### Title: GPU-Accelerated Grid of Expected Losses
### Aliases: expected_loss_grid_gpu

### ** Examples

## Not run: 
##D results <- expected_loss_grid_gpu(
##D   n = c(3, 5, 10), delta = c(0, 0.2, 0.5, 0.8), reps = 1e6
##D )
## End(Not run)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("expected_loss_grid_gpu", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("optimal_alpha")
### * optimal_alpha

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: optimal_alpha
### Title: Compute Optimal Alpha for Decision-Theoretic Frequentist Rule
### Aliases: optimal_alpha

### ** Examples

optimal_alpha(n = 10, delta1 = 0.5)
optimal_alpha(n = 5, delta1 = 0.8, pi1 = 0.3)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("optimal_alpha", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("pipeline_fdr")
### * pipeline_fdr

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: pipeline_fdr
### Title: Pipeline False Discovery Rate for Two-Stage Screening
### Aliases: pipeline_fdr

### ** Examples

# Typical screening scenario
pipeline_fdr(t_star = 0.80, tau = 1, n1 = 5, delta = 0.5, pi1 = 0.30)

# Stringent screen with low base rate
pipeline_fdr(t_star = 0.95, tau = 1, n1 = 10, delta = 0.8, pi1 = 0.10)

# Sweep over base rates
sapply(seq(0.05, 0.50, 0.05), function(p)
  pipeline_fdr(t_star = 0.80, tau = 1, n1 = 5, delta = 0.5, pi1 = p)$fdr_pipeline)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("pipeline_fdr", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("plot_base_rate")
### * plot_base_rate

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: plot_base_rate
### Title: Plot Base Rate Analysis
### Aliases: plot_base_rate

### ** Examples

br <- base_rate_analysis(n = 5, reps = 1000)
plot_base_rate(br)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("plot_base_rate", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("plot_decision_boundary")
### * plot_decision_boundary

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: plot_decision_boundary
### Title: Plot Decision Boundary
### Aliases: plot_decision_boundary

### ** Examples

plot_decision_boundary()
plot_decision_boundary(c_fp = 1.0, c_i = 0.5)  # more aggressive
plot_decision_boundary(c_fp = 2.0, c_i = 0.1)  # more conservative




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("plot_decision_boundary", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("plot_loss_surface")
### * plot_loss_surface

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: plot_loss_surface
### Title: Plot Loss Surface
### Aliases: plot_loss_surface

### ** Examples

cal <- calibrate_loss(n = 5, delta = c(0, 0.5), reps = 500)
plot_loss_surface(cal)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("plot_loss_surface", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("realized_loss")
### * realized_loss

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: realized_loss
### Title: Compute Realized Loss for Individual Decisions
### Aliases: realized_loss

### ** Examples

realized_loss("positive", true_delta = 0.5)  # correct: 0
realized_loss("inconclusive", true_delta = 0.5)  # waste: 0.2
realized_loss("positive", true_delta = 0)  # false positive: 1.0




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("realized_loss", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("realized_loss_magnitude")
### * realized_loss_magnitude

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: realized_loss_magnitude
### Title: Magnitude-Sensitive Realized Loss
### Aliases: realized_loss_magnitude

### ** Examples

# Standard: same cost regardless of magnitude
realized_loss("positive", true_delta = -2)  # 1.0

# Magnitude-sensitive: larger penalty for larger error
realized_loss_magnitude("positive", true_delta = -2)  # 2.0
realized_loss_magnitude("positive", true_delta = -0.1)  # 1.0




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("realized_loss_magnitude", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("run_app")
### * run_app

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: run_app
### Title: Launch Interactive Decision Explorer
### Aliases: run_app

### ** Examples

## Not run: 
##D run_app()
## End(Not run)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("run_app", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("sequential_decision")
### * sequential_decision

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: sequential_decision
### Title: Sequential Two-Stage Decision
### Aliases: sequential_decision

### ** Examples

sequential_decision(n_pilot = 5, n_confirm = 20, delta = 0.5)




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("sequential_decision", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
cleanEx()
nameEx("set_parallel")
### * set_parallel

flush(stderr()); flush(stdout())

base::assign(".ptime", proc.time(), pos = "CheckExEnv")
### Name: set_parallel
### Title: Set Parallel Backend
### Aliases: set_parallel

### ** Examples

set_parallel(workers = 4)
# Now expected_loss(), calibrate_loss(), etc. use 4 cores

set_parallel(backend = "sequential")  # disable




base::assign(".dptime", (proc.time() - get(".ptime", pos = "CheckExEnv")), pos = "CheckExEnv")
base::cat("set_parallel", base::get(".format_ptime", pos = 'CheckExEnv')(get(".dptime", pos = "CheckExEnv")), "\n", file=base::get(".ExTimings", pos = 'CheckExEnv'), append=TRUE, sep="\t")
### * <FOOTER>
###
cleanEx()
options(digits = 7L)
base::cat("Time elapsed: ", proc.time() - base::get("ptime", pos = 'CheckExEnv'),"\n")
grDevices::dev.off()
###
### Local variables: ***
### mode: outline-minor ***
### outline-regexp: "\\(> \\)?### [*]+" ***
### End: ***
quit('no')
