# Step 1: Recompile and document the updated changes
#devtools::document("robustRainfall")
#devtools::install("robustRainfall")
#
## Step 2: Clear workspace and activate the updated library framework
#library(robustRainfall)
#
## Step 3: Synthesize a typical right-skewed simulation dataset
#set.seed(42)
#daily_rainfall_data <- rgamma(n = 250, shape = 2.2, rate = 0.4)
#
## Add a few outliers to simulate historical extreme storms
#daily_rainfall_data[c(15, 82, 144)] <- daily_rainfall_data[c(15, 82, 144)] * 5
#
## Step 4: Run estimation model
#results <- fit_rainfall(
#  data = daily_rainfall_data,
#  target_dist = "Gamma",
#  alpha_grid = c(0.0, 0.1, 0.2, 0.3, 0.5),
#  initial_guess = c(2.0, 0.5)
#)
#
## --- Clean Numerical Tables Screen Printing ---
#
#cat("\n====================================================================\n")
#cat("                AUTOMATED OPTIMUM ALPHA COMPUTATION                 \n")
#cat("====================================================================\n")
#cat("The optimum alpha parameter minimizing total Parameter MSE is:", results$Optimum_Alpha, "\n\n")
#
#cat("====================================================================\n")
#cat("     ESTIMATION MATRIX PERFORMANCE INDEX (BIAS, SE, MSE, ARE)       \n")
#cat("====================================================================\n")
#print(results$Metrics_Table, row.names = FALSE)
#
#cat("\n====================================================================\n")
#cat("               INFORMATION CRITERIA LOGLIKELIHOOD MODEL              \n")
#cat("====================================================================\n")
#print(results$Goodness_Of_Fit, row.names = FALSE)
#
#
