set_parallel <- function(workers = NULL, backend = "multicore") {
  if (!requireNamespace("future", quietly = TRUE))
    stop("Install 'future' package: install.packages('future')")
  if (!requireNamespace("future.apply", quietly = TRUE))
    stop("Install 'future.apply' package: install.packages('future.apply')")

  if (is.null(workers)) workers <- max(1, parallel::detectCores() - 1)

  switch(backend,
    multicore = future::plan(future::multicore, workers = workers),
    multisession = future::plan(future::multisession, workers = workers),
    sequential = future::plan(future::sequential),
    stop("Unknown backend: ", backend)
  )

  message(sprintf("bayesDecisionR: parallel backend set to '%s' with %d workers.",
                  backend, workers))
  invisible(workers)
}

expected_loss_grid <- function(n = c(3, 5, 10),
                               delta = c(0, 0.2, 0.5, 0.8),
                               c_fp = 1.0, c_i = 0.2,
                               tau = 1.0, reps = 5000,
                               model = "gaussian") {

  scenarios <- expand.grid(n = n, delta = delta, stringsAsFactors = FALSE)

  if (requireNamespace("future.apply", quietly = TRUE)) {
    results <- future.apply::future_lapply(
      seq_len(nrow(scenarios)),
      function(i) {
        s <- scenarios[i, ]
        el <- expected_loss(s$n, s$delta, c_fp, c_i, tau, reps, model)
        el$n <- s$n
        el$delta <- s$delta
        el
      },
      future.seed = TRUE
    )
  } else {
    results <- lapply(seq_len(nrow(scenarios)), function(i) {
      s <- scenarios[i, ]
      el <- expected_loss(s$n, s$delta, c_fp, c_i, tau, reps, model)
      el$n <- s$n
      el$delta <- s$delta
      el
    })
  }

  do.call(rbind, results)
}

calibrate_loss_parallel <- function(n = 5, delta = c(0, 0.5),
                                    c_fp_range = seq(0.5, 2.0, 0.5),
                                    c_i_range = seq(0.05, 0.5, 0.05),
                                    tau = 1.0, reps = 2000, pi1 = 0.5) {

  grid <- expand.grid(c_fp = c_fp_range, c_i = c_i_range,
                      stringsAsFactors = FALSE)
  grid$threshold <- 1 - grid$c_i / grid$c_fp
  grid <- grid[grid$threshold > 0.5 & grid$threshold < 1, ]

  worker_fn <- function(g_idx) {
    cfp <- grid$c_fp[g_idx]
    ci <- grid$c_i[g_idx]
    results <- list()
    idx <- 1
    for (nv in n) {
      for (dv in delta) {
        el <- expected_loss(nv, dv, c_fp = cfp, c_i = ci, tau = tau, reps = reps)
        el_bopt <- el$expected_loss[el$method == "Bayes-Optimal"]
        el_nhst <- el$expected_loss[el$method == "NHST"]
        results[[idx]] <- data.frame(
          c_fp = cfp, c_i = ci, threshold = 1 - ci/cfp,
          n = nv, delta = dv,
          el_bayesopt = el_bopt, el_nhst = el_nhst,
          advantage = el_nhst - el_bopt,
          optimal_method = ifelse(el_bopt < el_nhst, "Bayes-Optimal", "NHST"),
          stringsAsFactors = FALSE
        )
        idx <- idx + 1
      }
    }
    do.call(rbind, results)
  }

  if (requireNamespace("future.apply", quietly = TRUE)) {
    chunks <- future.apply::future_lapply(
      seq_len(nrow(grid)), worker_fn, future.seed = TRUE
    )
  } else {
    chunks <- lapply(seq_len(nrow(grid)), worker_fn)
  }

  do.call(rbind, chunks)
}
