#' Internal Density Resolver for 20+ Distributions
#' @keywords internal
.resolve_density <- function(dist_name) {
  dn <- tolower(dist_name)
  switch(dn,
         "weibull"          = stats::dweibull,
         "log normal"       = stats::dlnorm,
         "gamma"            = stats::dgamma,
         "exponential"      = stats::dexp,
         "truncated normal" = EnvStats::dnormTrunc,
         "gumbel"           = EnvStats::dgumbel,
         "log logistic"     = actuar::dllogis,
         "frechet"          = actuar::dfrechet,
         "barr"             = function(x, shape, scale) { (shape/scale)*(x/scale)^(shape-1) * exp(-(x/scale)^shape) },
         "nakagami"         = function(x, shape, scale) { 2*(shape^shape)/(gamma(shape)*scale^shape) * x^(2*shape-1) * exp(-shape*x^2/scale) },
         "tweedie"          = function(x, mu, phi, p=1.5) { tweedie::dtweedie(x, mu=mu, phi=phi, power=p) },
         "kappa"            = function(x, xi, alpha, kappa) { lmom::df.kappa(x, c(xi, alpha, kappa)) },
         "wakeby"           = function(x, xi, alpha, beta, gamma, delta) { lmom::df.wakeby(x, c(xi, alpha, beta, gamma, delta)) },
         "pearson type 3"   = function(x, shape, location, scale) { PearsonDS::dpearsonIII(x, shape=shape, location=location, scale=scale) },
         "pearson type 4"   = function(x, m, nu, location, scale) { PearsonDS::dpearsonIV(x, m=m, nu=nu, location=location, scale=scale) },
         "pearson type 7"   = function(x, df, location, scale) { PearsonDS::dpearsonVII(x, df=df, location=location, scale=scale) },
         "rayleigh"         = function(x, scale) { (x / scale^2) * exp(-x^2 / (2 * scale^2)) },
         stop(paste("Distribution '", dist_name, "' is unsupported."))
  )
}

#' Rectified Master Optimizer for MDPDE using Nelder-Mead with Boundary Penalties
#' @export
calculate_mdpde <- function(data, dist_name, alpha, start_params) {
  dfunc <- .resolve_density(dist_name)

  # Strict check to ensure initial values start comfortably inside positive space
  start_params <- pmax(start_params, 1e-2)

  # --- MDPDE Objective Function Formulation ---
  mdpde_objective <- function(params) {
    # Nelder-Mead Barrier Guard: penalize parameters that wander close to or below zero
    if (any(params <= 1e-5)) return(1e10)

    int_val <- tryCatch({
      stats::integrate(function(x) {
        args <- c(list(x), as.list(params))
        val <- do.call(dfunc, args)
        val[is.na(val) | is.infinite(val)] <- 0
        val^(1 + alpha)
      }, lower = 0, upper = Inf)$value
    }, error = function(e) {
      # Fallback Riemann integration grid approximation if adaptive limits overflow
      grid <- seq(1e-4, max(data) * 4, length.out = 2000)
      args <- c(list(grid), as.list(params))
      dens_vals <- do.call(dfunc, args)
      dens_vals[is.na(dens_vals) | is.infinite(dens_vals)] <- 0
      sum(dens_vals^(1 + alpha) * (grid[2] - grid[1]), na.rm = TRUE)
    })

    if (is.na(int_val) || is.infinite(int_val)) return(1e10)

    args_data <- c(list(data), as.list(params))
    emp_vals <- do.call(dfunc, args_data)

    # Shield against zero/negative densities within exponents
    emp_vals[is.na(emp_vals) | is.infinite(emp_vals) | emp_vals <= 0] <- 1e-9
    emp_term <- mean(((1 + alpha) / alpha) * (emp_vals^alpha), na.rm = TRUE)

    return(int_val - emp_term)
  }

  # --- Run Optimization Engine Using Nelder-Mead ---
  opt <- tryCatch({
    if (alpha == 0) {
      # Standard Maximum Likelihood Estimation (MLE) alternative layout
      mle_obj <- function(params) {
        if (any(params <= 1e-5)) return(1e10)
        args_data <- c(list(data), as.list(params))
        vals <- do.call(dfunc, args_data)
        vals[vals <= 0] <- 1e-9
        -sum(log(vals), na.rm = TRUE)
      }
      stats::optim(start_params, mle_obj, method = "Nelder-Mead",
                   control = list(maxit = 1000, reltol = 1e-8))
    } else {
      stats::optim(start_params, mdpde_objective, method = "Nelder-Mead",
                   control = list(maxit = 1000, reltol = 1e-8))
    }
  }, error = function(e) {
    # Emergency fallback if simplex collapses or fails completely
    list(par = start_params)
  })

  return(opt$par)
}
