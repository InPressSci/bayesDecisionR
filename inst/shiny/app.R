library(shiny)
library(bayesDecisionR)

se_func  <- function(n) sqrt(2 / n)
rho_func <- function(tau, se) tau / sqrt(tau^2 + se^2)

fpr_analytical <- function(t_star, tau, n) {
  se <- se_func(n); rho <- rho_func(tau, se)
  2 * pnorm(-qnorm(t_star) / rho)
}

pow_analytical <- function(t_star, tau, n, delta) {
  se <- se_func(n); rho <- rho_func(tau, se)
  1 - pnorm(qnorm(t_star) / rho - delta / se)
}

bayes_risk <- function(t_star, tau, n, delta, pi1, c_fp, c_i) {
  (1 - pi1) * c_fp * fpr_analytical(t_star, tau, n) +
    pi1 * c_i * (1 - pow_analytical(t_star, tau, n, delta))
}

crossover_pi1 <- function(tau, n, delta, c_fp, c_i) {
  t_star <- 1 - c_i / c_fp
  fpr_bo <- fpr_analytical(t_star, tau, n)
  pow_bo <- pow_analytical(t_star, tau, n, delta)
  fpr_nh <- 0.05
  pow_nh <- 1 - pnorm(qnorm(0.975) - delta / se_func(n))
  R0_bo <- c_fp * fpr_bo; R0_nh <- c_fp * fpr_nh
  R1_bo <- c_i * (1 - pow_bo); R1_nh <- c_i * (1 - pow_nh)
  num <- R0_bo - R0_nh; den <- num + (R1_nh - R1_bo)
  if (den <= 0) return(NA)
  num / den
}


ui <- fluidPage(
  titlePanel("bayesDecisionR — Interactive Decision Explorer"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Data Input"),
      radioButtons("input_type", "Input type:",
                   c("Summary statistics" = "summary", "Simulate" = "simulate")),
      conditionalPanel(
        condition = "input.input_type == 'summary'",
        numericInput("m1", "Treatment mean:", 2.5, step = 0.1),
        numericInput("m2", "Control mean:", 1.8, step = 0.1),
        numericInput("sd1", "Treatment SD:", 1.2, min = 0.01, step = 0.1),
        numericInput("sd2", "Control SD:", 1.0, min = 0.01, step = 0.1),
        numericInput("n1", "Treatment n:", 8, min = 2, max = 100, step = 1),
        numericInput("n2", "Control n:", 8, min = 2, max = 100, step = 1)
      ),
      conditionalPanel(
        condition = "input.input_type == 'simulate'",
        numericInput("sim_n", "n per group:", 5, min = 2, max = 50),
        numericInput("sim_delta", "True effect (delta):", 0.5, step = 0.1),
        actionButton("resim", "Re-simulate", class = "btn-primary")
      ),
      hr(),
      h4("Loss Function"),
      sliderInput("c_fp", "Cost of false positive (c_FP):",
                  min = 0.1, max = 5, value = 1.0, step = 0.1),
      sliderInput("c_i", "Cost of inconclusive (c_I):",
                  min = 0.01, max = 1, value = 0.2, step = 0.01),
      hr(),
      h4("Prior"),
      sliderInput("tau", "Prior SD (tau):",
                  min = 0.1, max = 5, value = 1.0, step = 0.1),
      hr(),
      h4("Presets"),
      actionButton("preset_pilot", "Pilot study"),
      actionButton("preset_preclinical", "Preclinical"),
      actionButton("preset_regulatory", "Regulatory"),
      actionButton("preset_ecology", "Ecology"),
      actionButton("preset_psychology", "Psychology")
    ),
    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel("Decision",
          fluidRow(
            column(6, verbatimTextOutput("decision_output")),
            column(6, plotOutput("boundary_plot", height = "400px"))
          )
        ),
        tabPanel("Expected Loss",
          fluidRow(
            column(12,
              sliderInput("el_reps", "MC replicates:", 1000, 50000, 5000, step = 1000),
              plotOutput("el_plot", height = "350px"),
              tableOutput("el_table")
            )
          )
        ),
        tabPanel("Base Rate Explorer",
          fluidRow(
            column(4,
              sliderInput("pi1_delta", "Effect size (delta):", 0.1, 2.0, 0.5, step = 0.1),
              sliderInput("pi1_n", "Sample size (n):", 3, 20, 5, step = 1)
            ),
            column(8,
              plotOutput("pi1_risk_plot", height = "350px"),
              hr(),
              htmlOutput("pi1_crossover_info")
            )
          ),
          hr(),
          h4("Applicability diagnostic"),
          fluidRow(
            column(6, plotOutput("pi1_fdr_plot", height = "300px")),
            column(6, plotOutput("pi1_advantage_plot", height = "300px"))
          )
        ),
        tabPanel("Cost Explorer",
          fluidRow(
            column(4,
              sliderInput("cost_pi1", "Base rate (pi1):", 0.1, 0.9, 0.5, step = 0.05),
              sliderInput("cost_delta", "Effect size:", 0.1, 2.0, 0.5, step = 0.1),
              sliderInput("cost_n", "Sample size:", 3, 20, 5, step = 1)
            ),
            column(8,
              plotOutput("cost_heatmap", height = "400px"),
              hr(),
              htmlOutput("cost_optimal_info")
            )
          )
        ),
        tabPanel("Sensitivity",
          fluidRow(
            column(4,
              selectInput("sens_type", "Sensitivity dimension:",
                          c("Prior scale (tau)" = "tau",
                            "Sample size (n)" = "n",
                            "Cost ratio (c_I/c_FP)" = "cost_ratio",
                            "Effect size (delta)" = "delta")),
              sliderInput("sens_pi1", "Base rate (pi1):", 0.1, 0.9, 0.5, step = 0.05)
            ),
            column(8,
              plotOutput("sens_plot", height = "400px"),
              hr(),
              htmlOutput("sens_summary")
            )
          ),
          hr(),
          h4("Prior misspecification diagnostic"),
          plotOutput("prior_misspec_plot", height = "350px")
        ),
        tabPanel("Loss Surface",
          plotOutput("surface_plot", height = "450px")
        )
      )
    )
  )
)

server <- function(input, output, session) {

  sim_data <- reactiveValues(y1 = NULL, y2 = NULL)

  observeEvent(input$resim, {
    sim_data$y1 <- rnorm(input$sim_n, input$sim_delta, 1)
    sim_data$y2 <- rnorm(input$sim_n, 0, 1)
  }, ignoreNULL = FALSE)

  observeEvent(input$preset_pilot, {
    updateSliderInput(session, "c_fp", value = 1.0)
    updateSliderInput(session, "c_i", value = 0.2)
    updateSliderInput(session, "tau", value = 1.0)
  })
  observeEvent(input$preset_preclinical, {
    updateSliderInput(session, "c_fp", value = 1.0)
    updateSliderInput(session, "c_i", value = 0.5)
    updateSliderInput(session, "tau", value = 2.0)
  })
  observeEvent(input$preset_regulatory, {
    updateSliderInput(session, "c_fp", value = 3.0)
    updateSliderInput(session, "c_i", value = 0.05)
    updateSliderInput(session, "tau", value = 0.25)
  })
  observeEvent(input$preset_ecology, {
    updateSliderInput(session, "c_fp", value = 1.0)
    updateSliderInput(session, "c_i", value = 0.2)
    updateSliderInput(session, "tau", value = 1.0)
  })
  observeEvent(input$preset_psychology, {
    updateSliderInput(session, "c_fp", value = 1.0)
    updateSliderInput(session, "c_i", value = 0.3)
    updateSliderInput(session, "tau", value = 0.5)
  })

  result <- reactive({
    if (input$input_type == "summary") {
      bayes_decision(input$m1, input$m2,
                     n1 = input$n1, n2 = input$n2,
                     sd1 = input$sd1, sd2 = input$sd2,
                     tau = input$tau, c_fp = input$c_fp, c_i = input$c_i,
                     summary = TRUE)
    } else {
      req(sim_data$y1)
      bayes_decision(sim_data$y1, sim_data$y2,
                     tau = input$tau, c_fp = input$c_fp, c_i = input$c_i)
    }
  })

  output$decision_output <- renderPrint({ print(result()) })

  output$boundary_plot <- renderPlot({
    r <- result()
    pts <- data.frame(mu_post = r$posterior$mu_post,
                      sigma_post = r$posterior$sigma_post)
    plot_decision_boundary(c_fp = input$c_fp, c_i = input$c_i, add_points = pts)
    points(r$posterior$mu_post, r$posterior$sigma_post, pch = 19, cex = 2, col = "blue")
  })

  output$el_plot <- renderPlot({
    n_val <- if (input$input_type == "summary") input$n1 else input$sim_n
    deltas <- c(0, 0.2, 0.5, 0.8)
    el_list <- lapply(deltas, function(d) {
      el <- expected_loss(n_val, d, input$c_fp, input$c_i, input$tau, input$el_reps)
      el$delta <- d; el
    })
    el_all <- do.call(rbind, el_list)
    par(mar = c(4, 4, 3, 1))
    methods <- unique(el_all$method)
    cols <- c("NHST" = "black", "Bayes-0.95" = "blue",
              "Bayes-Optimal" = "red", "Bayes-Factor" = "purple")
    plot(NA, xlim = range(deltas), ylim = c(0, max(el_all$expected_loss) * 1.1),
         xlab = "True effect size (delta)", ylab = "Expected loss",
         main = paste0("Expected loss (n = ", n_val, ")"))
    for (m in methods) {
      sub <- el_all[el_all$method == m, ]
      lines(sub$delta, sub$expected_loss, col = cols[m], lwd = 2, type = "b", pch = 16)
    }
    legend("topright", methods, col = cols[methods], lwd = 2, pch = 16, bty = "n", cex = 0.9)
  })

  output$el_table <- renderTable({
    n_val <- if (input$input_type == "summary") input$n1 else input$sim_n
    el <- expected_loss(n_val, 0.5, input$c_fp, input$c_i, input$tau, input$el_reps)
    el[, c("method", "expected_loss", "accuracy", "inconclusive_rate")]
  }, digits = 3)

  output$pi1_risk_plot <- renderPlot({
    pi1_seq <- seq(0.01, 0.99, 0.01)
    t_star <- 1 - input$c_i / input$c_fp
    n <- input$pi1_n; d <- input$pi1_delta

    risk_bo <- sapply(pi1_seq, function(p) bayes_risk(t_star, input$tau, n, d, p, input$c_fp, input$c_i))
    risk_nh <- sapply(pi1_seq, function(p) {
      (1-p)*input$c_fp*0.05 + p*input$c_i*(1 - pow_analytical(0.975, Inf, n, d))
    })

    par(mar = c(4,4,3,1))
    plot(pi1_seq, risk_nh, type = "l", col = "black", lwd = 2,
         xlab = expression(pi[1]), ylab = "Bayes risk R(t, pi1)",
         main = "Bayes risk decomposition", ylim = c(0, max(risk_nh, risk_bo)*1.1))
    lines(pi1_seq, risk_bo, col = "red", lwd = 2)

    cross_idx <- which.min(abs(risk_bo - risk_nh))
    abline(v = pi1_seq[cross_idx], lty = 2, col = "grey40")
    text(pi1_seq[cross_idx], max(risk_nh)*0.9,
         sprintf("pi1* = %.2f", pi1_seq[cross_idx]), pos = 4, cex = 0.9)

    legend("topright", c("NHST", "Bayes-Optimal"), col = c("black","red"),
           lwd = 2, bty = "n")
  })

  output$pi1_crossover_info <- renderUI({
    cr <- crossover_pi1(input$tau, input$pi1_n, input$pi1_delta, input$c_fp, input$c_i)
    t_star <- 1 - input$c_i / input$c_fp
    HTML(sprintf(
      "<b>Crossover:</b> pi1* = %.3f<br>
       <b>Threshold:</b> t* = %.2f<br>
       <b>FPR bound:</b> %.1f%%<br>
       <b>Interpretation:</b> %s",
      cr, t_star, 2*(1-t_star)*100,
      ifelse(is.na(cr), "Cannot compute",
        ifelse(cr > 0.9, "Framework beneficial only in very high-pi1 domains",
          ifelse(cr > 0.5, "Framework beneficial in targeted programmes",
            "Framework broadly applicable")))
    ))
  })

  output$pi1_fdr_plot <- renderPlot({
    pi1_seq <- seq(0.1, 0.95, 0.05)
    t_star <- 1 - input$c_i / input$c_fp
    fdr_vals <- sapply(pi1_seq, function(p)
      pipeline_fdr(t_star, input$tau, input$pi1_n, input$pi1_delta, p, 0.05, 20))

    par(mar = c(4,4,3,1))
    plot(pi1_seq, fdr_vals*100, type = "b", pch = 16, col = "darkred", lwd = 2,
         xlab = expression(pi[1]), ylab = "Pipeline FDR (%)",
         main = "Pipeline FDR vs base rate", ylim = c(0, max(fdr_vals*100, na.rm=TRUE)*1.2))
    abline(h = c(5, 10), lty = 2, col = "grey60")
    text(0.15, 5.5, "5%", col = "grey40", cex = 0.8)
    text(0.15, 10.5, "10%", col = "grey40", cex = 0.8)
  })

  output$pi1_advantage_plot <- renderPlot({
    pi1_seq <- seq(0.1, 0.95, 0.05)
    t_star <- 1 - input$c_i / input$c_fp
    n <- input$pi1_n; d <- input$pi1_delta

    adv <- sapply(pi1_seq, function(p) {
      r_bo <- bayes_risk(t_star, input$tau, n, d, p, input$c_fp, input$c_i)
      pow_nh <- 1 - pnorm(qnorm(0.975) - d / se_func(n))
      r_nh <- (1-p)*input$c_fp*0.05 + p*input$c_i*(1 - pow_nh)
      (r_nh - r_bo) / r_nh * 100
    })

    par(mar = c(4,4,3,1))
    barplot(adv, names.arg = pi1_seq, col = ifelse(adv > 0, "#4daf4a", "#e41a1c"),
            border = NA, xlab = expression(pi[1]),
            ylab = "BO advantage over NHST (%)",
            main = "Where does the framework help?")
    abline(h = 0, lwd = 2)
  })

  output$cost_heatmap <- renderPlot({
    ci_grid <- seq(0.02, 0.5, 0.02)
    cfp_grid <- seq(0.5, 3.0, 0.25)
    grid <- expand.grid(c_i = ci_grid, c_fp = cfp_grid)
    grid$ratio <- grid$c_i / grid$c_fp
    grid$t_star <- 1 - grid$ratio

    n <- input$cost_n; d <- input$cost_delta; p <- input$cost_pi1

    grid$risk_bo <- mapply(function(ci, cfp) {
      ts <- 1 - ci/cfp
      if (ts <= 0.5 || ts >= 1) return(NA)
      bayes_risk(ts, input$tau, n, d, p, cfp, ci)
    }, grid$c_i, grid$c_fp)

    grid$risk_nh <- sapply(1:nrow(grid), function(i) {
      pow_nh <- 1 - pnorm(qnorm(0.975) - d / se_func(n))
      (1-p)*grid$c_fp[i]*0.05 + p*grid$c_i[i]*(1 - pow_nh)
    })

    grid$advantage <- (grid$risk_nh - grid$risk_bo) / grid$risk_nh * 100
    grid$advantage[is.na(grid$advantage)] <- 0

    par(mar = c(4,4,3,1))
    image(ci_grid, cfp_grid,
          matrix(grid$advantage, nrow = length(ci_grid)),
          col = colorRampPalette(c("#d73027","white","#1a9850"))(50),
          xlab = expression(c[I]), ylab = expression(c[FP]),
          main = sprintf("BO advantage (pi1=%.2f, n=%d, delta=%.1f)", p, n, d),
          zlim = c(-60, 60))
    contour(ci_grid, cfp_grid,
            matrix(grid$advantage, nrow = length(ci_grid)),
            levels = 0, add = TRUE, lwd = 2, labcex = 0.8)
    points(input$c_i, input$c_fp, pch = 4, cex = 2, lwd = 3, col = "blue")
  })

  output$cost_optimal_info <- renderUI({
    t_star <- 1 - input$c_i / input$c_fp
    n <- input$cost_n; d <- input$cost_delta; p <- input$cost_pi1

    r_bo <- bayes_risk(t_star, input$tau, n, d, p, input$c_fp, input$c_i)
    pow_nh <- 1 - pnorm(qnorm(0.975) - d / se_func(n))
    r_nh <- (1-p)*input$c_fp*0.05 + p*input$c_i*(1 - pow_nh)
    adv <- (r_nh - r_bo) / r_nh * 100

    HTML(sprintf(
      "<b>Current operating point:</b> c_I/c_FP = %.2f, t* = %.2f<br>
       <b>Bayes risk (BO):</b> %.4f<br>
       <b>Bayes risk (NHST):</b> %.4f<br>
       <b>Advantage:</b> %.1f%% %s<br>
       <b>Blue cross</b> on heatmap marks your current cost parameters.",
      input$c_i/input$c_fp, t_star, r_bo, r_nh, abs(adv),
      ifelse(adv > 0, "(BO preferred)", "(NHST preferred)")
    ))
  })

  output$sens_plot <- renderPlot({
    p <- input$sens_pi1
    par(mar = c(4,4,3,1))

    if (input$sens_type == "tau") {
      tau_seq <- seq(0.1, 5, 0.1)
      t_star <- 1 - input$c_i / input$c_fp
      risk <- sapply(tau_seq, function(t) bayes_risk(t_star, t, 5, 0.5, p, input$c_fp, input$c_i))
      fpr_vals <- sapply(tau_seq, function(t) fpr_analytical(t_star, t, 5) * 100)

      plot(tau_seq, risk, type = "l", lwd = 2, col = "red",
           xlab = expression(tau), ylab = "Bayes risk / FPR",
           main = "Sensitivity to prior scale", ylim = c(0, max(risk, fpr_vals/100)*1.2))
      par(new = TRUE)
      plot(tau_seq, fpr_vals, type = "l", lwd = 2, col = "blue", lty = 2,
           axes = FALSE, xlab = "", ylab = "", ylim = c(0, 50))
      axis(4, col = "blue", col.axis = "blue")
      mtext("FPR (%)", 4, line = 2.5, col = "blue")
      abline(h = 2*(1-t_star)*100, lty = 3, col = "blue")
      legend("topright", c("Bayes risk", "FPR (%)"), col = c("red","blue"),
             lwd = 2, lty = c(1,2), bty = "n")

    } else if (input$sens_type == "n") {
      n_seq <- 3:20
      t_star <- 1 - input$c_i / input$c_fp
      risk_bo <- sapply(n_seq, function(nn) bayes_risk(t_star, input$tau, nn, 0.5, p, input$c_fp, input$c_i))
      pow_nh_seq <- sapply(n_seq, function(nn) 1 - pnorm(qnorm(0.975) - 0.5/se_func(nn)))
      risk_nh <- (1-p)*input$c_fp*0.05 + p*input$c_i*(1-pow_nh_seq)

      plot(n_seq, risk_nh, type = "b", pch = 16, col = "black", lwd = 2,
           xlab = "n per group", ylab = "Bayes risk",
           main = "Sensitivity to sample size", ylim = c(0, max(risk_nh)*1.1))
      lines(n_seq, risk_bo, type = "b", pch = 16, col = "red", lwd = 2)
      legend("topright", c("NHST","Bayes-Optimal"), col = c("black","red"),
             lwd = 2, pch = 16, bty = "n")

    } else if (input$sens_type == "cost_ratio") {
      cr_seq <- seq(0.02, 0.5, 0.02)
      risk_bo <- sapply(cr_seq, function(cr) {
        ts <- 1 - cr; if(ts < 0.5) return(NA)
        bayes_risk(ts, input$tau, 5, 0.5, p, 1.0, cr)
      })
      pow_nh <- 1 - pnorm(qnorm(0.975) - 0.5/se_func(5))
      risk_nh <- sapply(cr_seq, function(cr) (1-p)*1.0*0.05 + p*cr*(1-pow_nh))

      plot(cr_seq, risk_nh, type = "l", col = "black", lwd = 2,
           xlab = expression(c[I]/c[FP]), ylab = "Bayes risk",
           main = "Sensitivity to cost ratio", ylim = c(0, max(risk_nh, risk_bo, na.rm=TRUE)*1.1))
      lines(cr_seq, risk_bo, col = "red", lwd = 2)
      legend("topleft", c("NHST","Bayes-Optimal"), col = c("black","red"),
             lwd = 2, bty = "n")

    } else {
      d_seq <- seq(0, 1.5, 0.05)
      t_star <- 1 - input$c_i / input$c_fp
      risk_bo <- sapply(d_seq, function(d) bayes_risk(t_star, input$tau, 5, d, p, input$c_fp, input$c_i))
      pow_nh <- sapply(d_seq, function(d) 1 - pnorm(qnorm(0.975) - d/se_func(5)))
      risk_nh <- (1-p)*input$c_fp*0.05 + p*input$c_i*(1-pow_nh)

      plot(d_seq, risk_nh, type = "l", col = "black", lwd = 2,
           xlab = expression(delta), ylab = "Bayes risk",
           main = "Sensitivity to effect size", ylim = c(0, max(risk_nh)*1.1))
      lines(d_seq, risk_bo, col = "red", lwd = 2)
      legend("topright", c("NHST","Bayes-Optimal"), col = c("black","red"),
             lwd = 2, bty = "n")
    }
  })

  output$sens_summary <- renderUI({
    t_star <- 1 - input$c_i / input$c_fp
    fpr_bound <- 2 * (1 - t_star) * 100
    cr <- crossover_pi1(input$tau, 5, 0.5, input$c_fp, input$c_i)
    HTML(sprintf(
      "<b>Current threshold:</b> t* = %.2f | <b>FPR bound:</b> %.1f%% | <b>Crossover pi1*:</b> %.3f",
      t_star, fpr_bound, ifelse(is.na(cr), 999, cr)))
  })

  output$prior_misspec_plot <- renderPlot({
    tau_true_seq <- c(0.25, 0.5, 1.0, 2.0, 5.0)
    t_star <- 1 - input$c_i / input$c_fp
    p <- input$sens_pi1

    risk_mat <- outer(tau_true_seq, tau_true_seq, Vectorize(function(tt, ta) {
      fpr <- fpr_analytical(t_star, ta, 5)
      pow <- pow_analytical(t_star, ta, 5, 0.5)
      (1 - p) * input$c_fp * fpr + p * input$c_i * (1 - pow)
    }))

    pow_nh <- 1 - pnorm(qnorm(0.975) - 0.5/se_func(5))
    risk_nh <- (1-p)*input$c_fp*0.05 + p*input$c_i*(1-pow_nh)
    adv_mat <- (risk_nh - risk_mat) / risk_nh * 100

    par(mar = c(4,4,3,2))
    image(1:5, 1:5, adv_mat,
          col = colorRampPalette(c("#d73027","white","#1a9850"))(50),
          xlab = expression(tau[analysis]), ylab = expression(tau[true]),
          main = "Prior misspecification: BO advantage (%)",
          axes = FALSE, zlim = c(-50, 50))
    axis(1, at = 1:5, labels = tau_true_seq)
    axis(2, at = 1:5, labels = tau_true_seq)
    for (i in 1:5) for (j in 1:5)
      text(i, j, sprintf("%.0f%%", adv_mat[i,j]), cex = 0.8)
    box()
  })

  output$surface_plot <- renderPlot({
    n_val <- if (input$input_type == "summary") input$n1 else input$sim_n
    cal <- calibrate_loss(n_val, delta = c(0, 0.5),
                          c_fp_range = seq(0.5, 3, 0.5),
                          c_i_range = seq(0.05, 0.5, 0.05),
                          reps = 1000)
    plot_loss_surface(cal, n_show = n_val, delta_show = 0.5)
  })
}

shinyApp(ui, server)
