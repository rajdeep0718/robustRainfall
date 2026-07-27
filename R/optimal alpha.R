#' Select the Optimal Tuning Parameter for MDPDE
#'
#' Selects the optimal tuning parameter alpha by minimizing the
#' leave-one-out empirical Cramer-von Mises distance proposed by
#' Fujisawa and Eguchi (2006) and used by Hazra (2025).
#'
#' @param data Numeric data vector.
#' @param dist_name Character distribution name.
#' @param alpha_grid Candidate alpha values.
#' @param start_params Initial parameter values.
#'
#' @return A list containing
#' \describe{
#'   \item{optimal_alpha}{Selected alpha}
#'   \item{optimal_parameters}{Estimated parameters}
#'   \item{cvm_values}{CVM values for every alpha}
#'   \item{results}{Summary data frame}
#' }
#'
#' @export

select_optimal_alpha <- function(
    data,
    dist_name,
    alpha_grid = seq(0,1,by=0.05),
    start_params){

  if(!is.numeric(data))
    stop("data must be numeric.")

  if(length(alpha_grid)==0)
    stop("alpha_grid is empty.")

  if(any(alpha_grid < 0))
    stop("alpha must be non-negative.")

  ##########################################################
  ## Storage
  ##########################################################

  cvm_values <- numeric(length(alpha_grid))

  parameter_list <- vector(
    "list",
    length(alpha_grid)
  )

  ##########################################################
  ## Loop over alpha values
  ##########################################################

  for(j in seq_along(alpha_grid)){

    alpha <- alpha_grid[j]

    message(
      "Evaluating alpha = ",
      alpha
    )

    ######################################################
    ## CVM
    ######################################################

    cvm_values[j] <-

      .compute_cvm_distance(

        data = data,

        dist_name = dist_name,

        alpha = alpha,

        start_params = start_params

      )

    ######################################################
    ## Parameter estimates
    ######################################################

    parameter_list[[j]] <-

      calculate_mdpde(

        data = data,

        dist_name = dist_name,

        alpha = alpha,

        start_params = start_params

      )

  }

  ##########################################################
  ## Best alpha
  ##########################################################

  best_index <-

    which.min(cvm_values)

  optimal_alpha <-

    alpha_grid[best_index]

  optimal_parameters <-

    parameter_list[[best_index]]

  ##########################################################
  ## Summary table
  ##########################################################

  results <-

    data.frame(

      alpha = alpha_grid,

      cvm = cvm_values

    )

  ##########################################################
  ## Return
  ##########################################################

  return(

    list(

      optimal_alpha = optimal_alpha,

      optimal_parameters = optimal_parameters,

      cvm_values = cvm_values,

      results = results

    )

  )

}
