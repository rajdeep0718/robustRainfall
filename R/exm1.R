# Step 1: Install development toolkit packages if missing



 ##if (!requireNamespace("devtools", quietly = TRUE)) {
  #install.packages("devtools")
#}

# Step 2: Document and generate your formal package namespace
#devtools::document("robustRainfall")
#
## Step 3: Compile and Install the library into your R library path
## This automatically handles, activates, and maps all specified distribution dependencies.
#devtools::install("robustRainfall")
#
## --- Practical Package Verification Script ---
#library(robustRainfall)
#
#
## 1. Sample synthetic skewed right, non-negative daily precipitation vector
#set.seed(123)
#daily_precipitation_data <- rgamma(n = 180, shape = 2.5, rate = 0.4)
#
## 2. Run the pipeline for a suitable distribution (Gamma)
#gamma_fit <- fit_rainfall(
#  data = daily_precipitation_data,
#  target_dist = "Gamma",
#  alpha_grid = c(0.0, 0.1, 0.2, 0.5),
#  initial_guess = c(1.8, 0.8)
#)
#
## Display the alternative distributions table
#print(gamma_fit$Alternative_Rainfall_Comparison_Table)
#
## 3. Test data validation guardrail with invalid input data (Negative precipitation check)
#tryCatch({
#  invalid_data <- c(12.5, 4.2, -1.5, 0.0, 8.4)
#  fit_rainfall(invalid_data, "Gamma", initial_guess = c(1.8, 0.2))
#}, error = function(e) {
#  cat("\nValidation Triggered Successfully:\n", e$message, "\n")
#})
#
