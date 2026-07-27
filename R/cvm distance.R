#' Internal Leave-One-Out Cramer-von Mises Distance
#'
#' Computes the empirical Cramer-von Mises (CVM) distance used for
#' selecting the optimal tuning parameter alpha according to
#' Hazra (2025), Equation (19).
#'
#' @param data Numeric data vector.
#' @param dist_name Character distribution name.
#' @param alpha MDPDE tuning parameter.
#' @param start_params Initial parameter values.
#'
#' @return Numeric CVM distance.
#'
#' @keywords internal

.compute_cvm_distance <- function(data,
                                  dist_name,
                                  alpha,
                                  start_params){

  n <- length(data)

  if(n < 5)
    stop("At least five observations are required.")

  ## obtain CDF

  pfunc <- .resolve_cdf(dist_name)

  ## order statistics

  ordered_data <- sort(data)

  cvm_sum <- 0

  for(i in seq_len(n)){

    ##############################################################
    ## Leave-One-Out Sample
    ##############################################################

    training_data <- data[-i]

    ##############################################################
    ## Estimate MDPDE
    ##############################################################

    theta_hat <- tryCatch(

      calculate_mdpde(

        data = training_data,

        dist_name = dist_name,

        alpha = alpha,

        start_params = start_params

      ),

      error = function(e){

        return(rep(NA, length(start_params)))

      }

    )

    if(any(is.na(theta_hat)))
      next

    ##############################################################
    ## Evaluate fitted CDF
    ##############################################################

    args <- c(

      list(ordered_data[i]),

      as.list(theta_hat)

    )

    fitted_cdf <- tryCatch(

      do.call(

        pfunc,

        args

      ),

      error=function(e){

        NA

      }

    )

    if(is.na(fitted_cdf))
      next

    ##############################################################
    ## Empirical CDF
    ##############################################################

    empirical_cdf <- i/(n+1)

    ##############################################################
    ## CVM contribution
    ##############################################################

    cvm_sum <- cvm_sum +

      (empirical_cdf-fitted_cdf)^2

  }

  ##############################################################
  ## Final CVM
  ##############################################################

  cvm_distance <- cvm_sum/n

  return(cvm_distance)

}
