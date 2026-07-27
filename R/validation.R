#' Master Rainfall Modeling Gateway - Tabular Performance Engine
#' @export
fit_rainfall <- function(data, target_dist, alpha_grid = c(0.0, 0.1, 0.2, 0.3, 0.5), initial_guess) {

  # Validate input data array
  clean_data <- validate_rainfall_data(data, target_dist)

  # Pre-allocate a tidy structured storage framework
  performance_summary <- data.frame()
  gof_summary <- data.frame()

  # Loop across parameter alpha tuning layers
  for (a in alpha_grid) {
    pars <- calculate_mdpde(clean_data, target_dist, alpha = a, start_params = initial_guess)
    #metrics <- calculate_metrics(clean_data, target_dist, alpha = a, estimated_params = pars)

    # Track statistics across parameter indexes
   # for (p_idx in 1:length(pars)) {
   #   row_entry <- data.frame(
   #     Alpha = a,
   #     Parameter_Index = paste0("Param_", p_idx),
   #     Estimate = pars[p_idx],
   #     Bias = metrics$Bias[p_idx],
   #     SE = metrics$SE[p_idx],
   #     MSE = metrics$MSE[p_idx],
   #     ARE = metrics$ARE[p_idx]
   #   )
   #   performance_summary <- rbind(performance_summary, row_entry)
   # }

    # Calculate Goodness-of-Fit stats
    dfunc <- .resolve_density(target_dist)
    args_data <- c(list(clean_data), as.list(pars))
    loglik <- sum(log(do.call(dfunc, args_data) + 1e-9), na.rm = TRUE)

    aic_val <- 2 * length(pars) - 2 * loglik
    bic_val <- log(length(clean_data)) * length(pars) - 2 * loglik

    gof_entry <- data.frame(Alpha = a, AIC = aic_val, BIC = bic_val)
    gof_summary <- rbind(gof_summary, gof_entry)
  }

  # --- Automated Selection of Optimum Alpha ---
  # Defined as the alpha value that minimizes the cumulative structural parameter MSE
  #agg_mse <- aggregate(MSE ~ Alpha, data = performance_summary, FUN = sum)
  #optimum_alpha <- agg_mse$Alpha[which.min(agg_mse$MSE)]

  return(list(
    Optimum_Alpha = optimum_alpha,
    Metrics_Table = performance_summary,
    Goodness_Of_Fit = gof_summary
  ))
}
