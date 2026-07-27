#' Calculate SE, Bias, MSE, and Asymptotic Relative Efficiency (ARE)
#' @export
#calculate_metrics <- function(data, dist_name, alpha, estimated_params, B = 1000) {
#  n_pars <- length(estimated_params)
#  boot_mdpde <- matrix(NA, nrow = B, ncol = n_pars)
#  boot_mle   <- matrix(NA, nrow = B, ncol = n_pars)
#
#  mle_base <- calculate_mdpde(data, dist_name, alpha = 0, start_params = estimated_params)
#
#  for (b in 1:B) {
#    boot_sample <- sample(data, size = length(data), replace = TRUE)
#
#    boot_mdpde[b, ] <- tryCatch({
#      calculate_mdpde(boot_sample, dist_name, alpha = alpha, start_params = estimated_params)
#    }, error = function(e) estimated_params)
#
#    boot_mle[b, ] <- tryCatch({
#      calculate_mdpde(boot_sample, dist_name, alpha = 0, start_params = mle_base)
#    }, error = function(e) mle_base)
#  }
#
#  # Calculate metrics safely removing any residual invalid entries
#  se_val   <- apply(boot_mdpde, 2, stats::sd, na.rm = TRUE)
#  bias_val <- apply(boot_mdpde, 2, function(x) mean(x, na.rm = TRUE)) - estimated_params
#  mse_val  <- (bias_val^2) + (se_val^2)
#
#  var_mle   <- apply(boot_mle, 2, stats::var, na.rm = TRUE)
#  var_mdpde <- apply(boot_mdpde, 2, stats::var, na.rm = TRUE)
#  are_val   <- var_mle / (var_mdpde + 1e-9)
#
#  # Clean final outputs from any remaining structural edge-case NaNs
#  se_val[is.na(se_val)]     <- 0
#  bias_val[is.na(bias_val)] <- 0
#  mse_val[is.na(mse_val)]   <- 0
#  are_val[is.na(are_val) | is.infinite(are_val)] <- 1.0
#
#  return(list(SE = se_val, Bias = bias_val, MSE = mse_val, ARE = are_val))
#}
#
