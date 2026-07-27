#' Internal CDF Resolver
#'
#' Returns the cumulative distribution function corresponding to
#' the selected probability distribution.
#'
#' @keywords internal
.resolve_cdf <- function(dist_name){

  dn <- tolower(dist_name)

  switch(

    dn,

    "weibull" =
      stats::pweibull,

    "log normal" =
      stats::plnorm,

    "gamma" =
      stats::pgamma,

    "exponential" =
      stats::pexp,

    "truncated normal" =
      EnvStats::pnormTrunc,

    "gumbel" =
      EnvStats::pgumbel,

    "log logistic" =
      actuar::pllogis,

    "frechet" =
      actuar::pfrechet,

    "barr" =
      function(q, shape, scale){

        1-exp(-(q/scale)^shape)

      },

    "nakagami" =
      function(q, shape, scale){

        stats::pgamma(
          shape*q^2/scale,
          shape=shape
        )

      },

    "tweedie" =
      function(q, mu, phi, p=1.5){

        tweedie::ptweedie(
          q,
          mu=mu,
          phi=phi,
          power=p
        )

      },

    "kappa" =
      function(q,
               xi,
               alpha,
               kappa){

        lmom::cdfkap(
          q,
          para=c(
            xi,
            alpha,
            kappa
          )
        )

      },

    "wakeby" =
      function(q,
               xi,
               alpha,
               beta,
               gamma,
               delta){

        lmom::cdfwak(
          q,
          para=c(
            xi,
            alpha,
            beta,
            gamma,
            delta
          )
        )

      },

    "pearson type 3" =
      function(q,
               shape,
               location,
               scale){

        PearsonDS::ppearsonIII(
          q,
          shape=shape,
          location=location,
          scale=scale
        )

      },

    "pearson type 4" =
      function(q,
               m,
               nu,
               location,
               scale){

        PearsonDS::ppearsonIV(
          q,
          m=m,
          nu=nu,
          location=location,
          scale=scale
        )

      },

    "pearson type 7" =
      function(q,
               df,
               location,
               scale){

        PearsonDS::ppearsonVII(
          q,
          df=df,
          location=location,
          scale=scale
        )

      },

    "rayleigh" =
      function(q,
               scale){

        1-exp(-q^2/(2*scale^2))

      },

    stop(
      paste(
        "Unsupported distribution:",
        dist_name
      )
    )

  )

}
