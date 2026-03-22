"_PACKAGE"

.onAttach <- function(libname, pkgname) {
  diag <- check_system_capabilities(silent = TRUE)
  msgs <- character(0)
  msgs <- c(msgs, sprintf("CPU cores available: %d", diag$cpu_cores))
  if (diag$has_future) {
    msgs <- c(msgs, "Parallel backend: ready (future + future.apply)")
    msgs <- c(msgs, sprintf("  -> Use set_parallel(%d) for speedup",
                            max(1L, diag$cpu_cores - 1L)))
  } else {
    msgs <- c(msgs, "Parallel backend: not available")
    msgs <- c(msgs, "  -> install.packages(c('future', 'future.apply'))")
  }
  if (!diag$has_torch) {
    msgs <- c(msgs, "GPU acceleration: not available (torch not installed)")
  } else if (!diag$torch_loaded) {
    msgs <- c(msgs, "GPU acceleration: torch installed but runtime missing")
    if (nzchar(diag$cuda_advice))
      msgs <- c(msgs, paste0("  -> ", strsplit(diag$cuda_advice, "\n")[[1]][1]))
  } else if (diag$has_cuda) {
    msgs <- c(msgs, sprintf("GPU acceleration: CUDA ready (%s)", diag$cuda_device))
  } else {
    msgs <- c(msgs, "GPU acceleration: CPU-only mode (no CUDA GPU)")
  }
  packageStartupMessage(paste0("bayesDecisionR v",
                               utils::packageVersion(pkgname)))
  packageStartupMessage(paste(msgs, collapse = "\n"))
}

check_system_capabilities <- function(silent = FALSE) {
  result <- list(
    cpu_cores = parallel::detectCores(),
    has_future = FALSE, has_torch = FALSE, torch_loaded = FALSE,
    has_cuda = FALSE, cuda_device = "", cuda_version_system = "",
    cuda_version_torch = "", torch_message = "", cuda_advice = ""
  )

  result$has_future <- requireNamespace("future", quietly = TRUE) &&
                       requireNamespace("future.apply", quietly = TRUE)

  result$has_torch <- requireNamespace("torch", quietly = TRUE)
  if (result$has_torch) {
    tryCatch({
      torch::torch_tensor(1)
      result$torch_loaded <- TRUE
      tryCatch({
        result$has_cuda <- torch::cuda_is_available()
        if (result$has_cuda) {
          result$cuda_device <- tryCatch(
            tryCatch(get("cuda_get_device_name", envir = asNamespace("torch"))(0L), error = function(e) "Unknown"), error = function(e) "Unknown GPU"
          )
        }
      }, error = function(e) NULL)
    }, error = function(e) {
      result$torch_loaded <- FALSE
      result$torch_message <- conditionMessage(e)
      if (grepl("Lantern", result$torch_message, fixed = TRUE)) {
        result$torch_message <- "torch installed but Lantern runtime not found."
        result$cuda_advice <- "Run: torch::install_torch()"
      }
    })
    nvcc_ver <- tryCatch({
      out <- system2("nvcc", "--version", stdout = TRUE, stderr = TRUE)
      m <- regmatches(out, regexpr("[0-9]+\\.[0-9]+", out))
      ver <- m[grepl("^[0-9]+\\.[0-9]+$", m)]
      if (length(ver) > 0) ver[length(ver)] else ""
    }, error = function(e) "", warning = function(w) "")
    if (nzchar(nvcc_ver) && !result$has_cuda && result$has_torch) {
      supported <- "11.8, 12.1, 12.4"
      result$cuda_version_system <- paste0("CUDA toolkit ", nvcc_ver)
      result$cuda_version_torch <- supported
      if (!result$torch_loaded) {
        n_cores <- max(1L, result$cpu_cores - 1L)
        result$cuda_advice <- paste0(
          "CUDA ", nvcc_ver, " detected but torch runtime not installed.\n",
          "torch supports CUDA: ", supported, "\n",
          "Options:\n",
          "  1. Upgrade CUDA to a supported version: ",
          "https://developer.nvidia.com/cuda-downloads\n",
          "  2. Use CPU parallel: set_parallel(", n_cores, ")")
      }
    }
  }

  if (!silent) {
    cat("=== bayesDecisionR System Diagnostics ===\n\n")
    cat(sprintf("CPU cores:         %d\n", result$cpu_cores))
    cat(sprintf("Parallel backend:  %s\n",
                if (result$has_future) "READY" else "not available"))
    if (!result$has_future)
      cat("  Fix: install.packages(c('future', 'future.apply'))\n")
    cat(sprintf("\ntorch package:     %s\n",
                if (result$has_torch) "installed" else "not installed"))
    if (result$has_torch) {
      cat(sprintf("torch runtime:     %s\n",
                  if (result$torch_loaded) "loaded" else "NOT loaded"))
      cat(sprintf("CUDA GPU:          %s\n",
                  if (result$has_cuda)
                    paste0("YES (", result$cuda_device, ")")
                  else "no"))
      if (nzchar(result$cuda_version_system))
        cat(sprintf("System CUDA:       %s\n", result$cuda_version_system))
    }
    if (nzchar(result$cuda_advice))
      cat(sprintf("\nADVICE:\n  %s\n",
                  gsub("\n", "\n  ", result$cuda_advice)))
    cat("\n=== Recommended ===\n")
    if (result$has_cuda) {
      cat("  expected_loss_gpu() / expected_loss_grid_gpu()\n")
    } else if (result$has_future) {
      cat(sprintf("  set_parallel(%d); expected_loss_grid()\n",
                  max(1L, result$cpu_cores - 1L)))
    } else {
      cat("  expected_loss()  # single-core\n")
    }
  }
  invisible(result)
}
