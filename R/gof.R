#' Fit MDPDE using the Optimal Tuning Parameter
#'
#' Fits the Minimum Density Power Divergence Estimator (MDPDE)
#' by automatically selecting the optimal tuning parameter
#' using the leave-one-out Cramer-von Mises criterion
#' described by Hazra (2025).
#'
#' @param data Numeric vector.
#' @param dist_name Character string specifying the distribution.
#' @param alpha_grid Candidate alpha values.
#' @param start_params Initial parameter values.
#'
#' @return An object of class "mdpde_fit".
#'
#' @export

fit_optimal_mdpde <- function(
    data,
    dist_name,
    alpha_grid = seq(0,1,0.05),
    start_params){

  #########################################
  ## Input checking
  #########################################

  if(!is.numeric(data))
    stop("data must be numeric.")

  if(length(data)<5)
    stop("At least five observations are required.")

  #########################################
  ## Alpha selection
  #########################################

  alpha_fit <-

    select_optimal_alpha(

      data=data,

      dist_name=dist_name,

      alpha_grid=alpha_grid,

      start_params=start_params

    )

  #########################################
  ## Final fit
  #########################################

  final_parameters <-

    calculate_mdpde(

      data=data,

      dist_name=dist_name,

      alpha=alpha_fit$optimal_alpha,

      start_params=start_params

    )

  #########################################
  ## Log-likelihood
  #########################################

  dfunc <- .resolve_density(dist_name)

  args <- c(

    list(data),

    as.list(final_parameters)

  )

  dens <- tryCatch(

    do.call(

      dfunc,

      args

    ),

    error=function(e){

      rep(NA,length(data))

    }

  )

  dens[dens<=0] <- 1e-12

  logLik <- sum(log(dens))

  #########################################
  ## Number of parameters
  #########################################

  k <- length(final_parameters)

  #########################################
  ## Sample size
  #########################################

  n <- length(data)

  #########################################
  ## Information Criteria
  #########################################

  AIC <- -2*logLik + 2*k

  BIC <- -2*logLik + log(n)*k

  #########################################
  ## Output
  #########################################

  output <- list(

    distribution = dist_name,

    alpha = alpha_fit$optimal_alpha,

    parameters = final_parameters,

    logLik = logLik,

    AIC = AIC,

    BIC = BIC,

    cvm = alpha_fit$cvm_values,

    alpha_grid = alpha_grid,

    selection_table = alpha_fit$results,

    call = match.call()

  )

  class(output) <- "mdpde_fit"

  return(output)

}
