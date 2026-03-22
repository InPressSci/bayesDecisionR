run_app <- function() {
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The 'shiny' package is required. Install it with:\n",
         "  install.packages('shiny')", call. = FALSE)
  }
  app_dir <- system.file("shiny", package = "bayesDecisionR")
  if (app_dir == "") {
    stop("Shiny app not found. Try reinstalling bayesDecisionR.", call. = FALSE)
  }
  shiny::runApp(app_dir, display.mode = "normal")
}
