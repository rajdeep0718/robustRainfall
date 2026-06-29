#' Validate Input Dataset and Check Distribution Suitability
#' @param data Numeric vector of dataset values.
#' @param dist_name Character string naming the distribution.
#' @return Cleaned numeric vector.
#' @export
validate_rainfall_data <- function(data, dist_name) {
  # 1. Missing Value and Type Guarding
  if (!is.numeric(data)) {
    stop("Critical Error: Dataset must be entirely numeric.")
  }

  if (any(is.na(data))) {
    warning("Dataset contains missing values (NA). These have been automatically removed.")
    data <- data[!is.na(data)]
  }

  # 2. Daily Rainfall Bound Constraints (Value must be >= 0)
  if (any(data < 0)) {
    stop("Critical Error: Dataset contains negative values. Rainfall datasets can only contain positive values or 0.")
  }

  # 3. Climatological & Distribution Suitability Flagging
  unsuitable_dist <- c("gumbel", "frechet", "truncated normal", "pearson type 4", "pearson type 7", "pearson type 8", "pearson type 9")

  if (tolower(dist_name) %in% unsuitable_dist) {
    warning(paste0("Warning: The chosen distribution '", dist_name, "' is an extreme-value or specialized distribution that may not be physically suitable or ideal for modeling standard daily rainfall accumulations."))
  }

  return(data)
}
