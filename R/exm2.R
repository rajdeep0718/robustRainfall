# 1. Load your newly installed robust library framework
#library(robustRainfall)
#
## 2. Synthesize a mock positive right-skewed daily precipitation dataset
#set.seed(789)
#daily_rainfall_data <- rgamma(n = 200, shape = 2.0, rate = 0.4)
#
## 3. Execute core estimation logic across your selected alpha array
#results <- fit_rainfall(
#  data = daily_rainfall_data,
#  target_dist = "Gamma",
#  alpha_grid = c(0.0, 0.1, 0.2, 0.3, 0.5),
#  initial_guess = c(1.5, 0.3)
#)
#
## --- Clear Output Reports ---
#
#cat("\n========================================================\n")
#cat("      MDPDE OPTIMUM TUNING TUNER IDENTIFICATION        \n")
#cat("========================================================\n")
#cat("The calculated optimum alpha value minimizing parameter MSE is:", results$Optimum_Alpha, "\n\n")
#
#cat("========================================================\n")
#cat("  DIVERGENCE METRICS MATRIX (BIAS, SE, MSE, AND ARE)   \n")
#cat("========================================================\n")
#print(results$Metrics_Table, row.names = FALSE)
#
#cat("\n========================================================\n")
#cat("            CRITERION GOODNESS OF FIT METRICS           \n")
#cat("========================================================\n")
#print(results$Goodness_Of_Fit, row.names = FALSE)
#print(gamma_fit$Alternative_Rainfall_Comparison_Table)
#
