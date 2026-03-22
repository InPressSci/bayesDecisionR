bayes_posterior <- function(y1, y2, n1 = NULL, n2 = NULL,
                            sd1 = NULL, sd2 = NULL,
                            tau = 1.0, summary = FALSE) {
  if (summary) {
    if (is.null(n1) || is.null(n2) || is.null(sd1) || is.null(sd2))
      stop("When summary = TRUE, n1, n2, sd1, sd2 must be provided.")
    m1 <- y1; m2 <- y2
    v1 <- sd1^2; v2 <- sd2^2
  } else {
    y1 <- as.numeric(y1); y2 <- as.numeric(y2)
    n1 <- length(y1); n2 <- length(y2)
    m1 <- mean(y1); m2 <- mean(y2)
    v1 <- var(y1); v2 <- var(y2)
    sd1 <- sqrt(v1); sd2 <- sqrt(v2)
  }

  d_hat <- m1 - m2
  sp2 <- ((n1 - 1) * v1 + (n2 - 1) * v2) / (n1 + n2 - 2)
  sp <- sqrt(sp2)
  se2 <- sp2 * (1 / n1 + 1 / n2)
  se <- sqrt(se2)
  df <- n1 + n2 - 2

  sigma2_post <- 1 / (1 / tau^2 + 1 / se2)
  mu_post <- sigma2_post * (d_hat / se2)
  sigma_post <- sqrt(sigma2_post)
  p_positive <- 1 - pnorm(0, mu_post, sigma_post)

  structure(list(
    d_hat = d_hat, se = se, sp = sp, df = df,
    mu_post = mu_post, sigma_post = sigma_post,
    p_positive = p_positive,
    cri_low = mu_post - qnorm(0.975) * sigma_post,
    cri_high = mu_post + qnorm(0.975) * sigma_post,
    tau = tau, n1 = n1, n2 = n2,
    m1 = m1, m2 = m2, sd1 = sd1, sd2 = sd2
  ), class = "bayes_posterior")
}

bayes_factor <- function(d, se = NULL, tau = 1.0) {
  if (inherits(d, "bayes_posterior")) {
    se <- d$se
    d <- d$d_hat
  }
  if (is.null(se)) stop("se must be provided.")
  se2 <- se^2
  tau2 <- tau^2
  sqrt(se2 / (se2 + tau2)) * exp(d^2 * tau2 / (2 * se2 * (se2 + tau2)))
}
