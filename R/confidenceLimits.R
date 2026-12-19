# Confidence limits found by inverting a noncentral distribution: each limit
# is the parameter value at which the observed statistic sits at the required
# percentile (Steiger & Fouladi, 1997; Smithson, 2001; Steiger, 2004).
# The noncentral probabilities come from pf() and pt() in the stats package.
#
# pt() is accurate only while the noncentrality parameter is no larger than
# 37.62 in absolute value, and it returns 1 when the observed t is beyond
# about 38.6 with a very large df. Whenever the observed t or one of its
# limits reaches that region, the same noncentral t probability is obtained
# by numerical integration of its definition instead (prob_t_below_integral).
#
# Known limitation, inherited from pf(): accuracy is lost when the
# noncentrality parameter is in the millions (for example R2 = .50 with N in
# the millions). R itself warns that full precision may not have been
# achieved when this happens.

# pt() is trusted only while the observed t and both limits are inside this
nct_trusted_range <- 37.5

# pf() never returns when the noncentrality parameter is beyond about 1.8e16,
# so no noncentrality larger than this is ever passed to it
ncf_largest_noncentrality <- 1e15


check_conf_level <- function(conf_level) {
     if (length(conf_level) != 1 || !is.finite(conf_level) || conf_level <= 0 || conf_level >= 1) {
          stop("The confidence level must be a single number between 0 and 1.", call. = FALSE)
     }
}


# Limits for the noncentrality parameter of an observed F. A limit that does
# not exist (the observed F is below the required percentile even when the
# noncentrality is zero) is returned as NA.
get_ncf_limits <- function(F_value, df1, df2, conf_level) {
     check_conf_level(conf_level)
     if (length(F_value) != 1 || !is.finite(F_value) || F_value < 0) {
          stop("The F-value must be a single non-negative, finite number.", call. = FALSE)
     }
     if (length(df1) != 1 || length(df2) != 1 || !is.numeric(df1) || !is.numeric(df2) ||
         is.na(df1) || is.na(df2) || df1 <= 0 || df2 <= 0) {
          stop("The degrees of freedom must be positive numbers.", call. = FALSE)
     }
     F_value <- as.numeric(F_value)
     df1 <- as.numeric(df1)
     df2 <- as.numeric(df2)

     tail_prob <- (1 - conf_level) / 2
     prob_at_zero <- stats::pf(F_value, df1, df2)

     # Probability of an F at or below the observed one; falls as lambda rises
     prob_below <- function(lambda) {
          if (lambda == 0) {
               return(prob_at_zero)
          }
          stats::pf(F_value, df1, df2, ncp = lambda)
     }

     find_limit <- function(target) {
          if (prob_at_zero <= target) {
               return(NA_real_)
          }
          upper <- max(1, 2 * df1 * F_value)
          for (attempt in 1:200) {
               if (upper > ncf_largest_noncentrality) {
                    return(ncf_limit_perfect_fit(F_value, df1, df2, target))
               }
               prob_upper <- prob_below(upper)
               if (is.na(prob_upper)) {
                    stop("A confidence limit could not be calculated for this F-value.", call. = FALSE)
               }
               if (prob_upper <= target) {
                    break
               }
               upper <- 2 * upper
          }
          stats::uniroot(function(lambda) prob_below(lambda) - target,
                         lower = 0, upper = upper,
                         tol = 1e-10, maxiter = 1000)$root
     }

     output <- list()
     output$LL <- find_limit(1 - tail_prob)
     output$UL <- find_limit(tail_prob)
     return(output)
}


# Limit for the noncentrality parameter when the F-value is so large (an
# essentially perfect fit) that the limit is beyond what pf() can be given.
# With a noncentrality this large the numerator of F is, in effect, the
# constant (lambda + df1) / df1, so F is that constant divided by a
# chi-square over its df2, and the limit follows from the chi-square
# distribution directly.
ncf_limit_perfect_fit <- function(F_value, df1, df2, target) {
     if (is.finite(df2)) {
          chisq_over_df2 <- stats::qchisq(target, df2, lower.tail = FALSE) / df2
     } else {
          chisq_over_df2 <- 1
     }
     lambda <- df1 * (F_value * chisq_over_df2 - 1)
     max(0, min(lambda, .Machine$double.xmax / 4))
}


# Limits for the noncentrality parameter of an observed t.
get_nct_limits <- function(t_value, df, conf_level) {
     check_conf_level(conf_level)
     if (length(t_value) != 1 || !is.finite(t_value)) {
          stop("The t-value must be a single finite number.", call. = FALSE)
     }
     if (length(df) != 1 || !is.finite(df) || df <= 0) {
          stop("The degrees of freedom must be a positive, finite number.", call. = FALSE)
     }
     t_value <- as.numeric(t_value)
     df <- as.numeric(df)

     # pt() is used when the observed t and both limits are inside the range
     # where it can be trusted. Its warnings are not passed on because the
     # limits are recalculated by integration whenever that range is left.
     limits <- tryCatch({
          pt_trusted <- abs(t_value) <= nct_trusted_range
          if (pt_trusted) {
               limits <- solve_nct_limits(t_value, df, conf_level, prob_t_below = function(t_value, df, delta) {
                    suppressWarnings(stats::pt(t_value, df, ncp = delta))
               })
               pt_trusted <- max(abs(c(limits$LL, limits$UL))) <= nct_trusted_range
          }
          if (!pt_trusted) {
               limits <- solve_nct_limits(t_value, df, conf_level, prob_t_below = prob_t_below_integral)
          }
          limits
     }, error = function(e) {
          stop("A confidence interval could not be calculated for this t-value.", call. = FALSE)
     })

     return(limits)
}


# Probability of a t at or below t_value when the noncentrality is delta,
# by numerical integration. A noncentral t is (Z + delta) / S, where Z is
# standard normal and S is the square root of an independent chi-square
# divided by its df, so the probability is pnorm(t * S - delta) averaged over
# the distribution of S. Used where pt() cannot be trusted.
prob_t_below_integral <- function(t_value, df, delta) {
     if (t_value < 0) {
          return(1 - prob_t_below_integral(-t_value, df, -delta))
     }
     if (t_value == 0) {
          return(stats::pnorm(-delta))
     }

     S_lowest  <- sqrt(stats::qchisq(1e-18, df) / df)
     S_highest <- sqrt(stats::qchisq(1e-18, df, lower.tail = FALSE) / df)

     # pnorm(t * S - delta) is 0 for S below this range and 1 for S above it
     lower <- max(S_lowest,  (delta - 8.3) / t_value)
     upper <- min(S_highest, (delta + 8.3) / t_value)
     if (upper <= S_lowest) {
          return(1)
     }
     if (lower >= S_highest) {
          return(0)
     }

     prob_S_above <- stats::pchisq(df * upper^2, df, lower.tail = FALSE)
     integrand <- function(s) {
          stats::pnorm(t_value * s - delta) * 2 * df * s * stats::dchisq(df * s^2, df)
     }
     prob_S_within <- stats::integrate(integrand, lower = lower, upper = upper,
                                       rel.tol = 1e-10, subdivisions = 1000L)$value
     min(1, max(0, prob_S_above + prob_S_within))
}


# Finds both limits, given a function for the noncentral t probability
solve_nct_limits <- function(t_value, df, conf_level, prob_t_below) {
     tail_prob <- (1 - conf_level) / 2

     # Probability of a t at or below the observed one; falls as delta rises
     prob_below <- function(delta) {
          prob_t_below(t_value, df, delta)
     }

     find_limit <- function(target) {
          step <- max(1, abs(t_value))
          lower <- t_value - step
          upper <- t_value + step
          for (attempt in 1:200) {
               prob_lower <- prob_below(lower)
               prob_upper <- prob_below(upper)
               if (is.na(prob_lower) || is.na(prob_upper)) {
                    stop("A confidence limit could not be calculated for this t-value.", call. = FALSE)
               }
               if (prob_lower >= target && prob_upper <= target) {
                    break
               }
               if (prob_lower < target) {
                    lower <- lower - step
               }
               if (prob_upper > target) {
                    upper <- upper + step
               }
          }
          stats::uniroot(function(delta) prob_below(delta) - target,
                         lower = lower, upper = upper,
                         tol = 1e-10, maxiter = 1000)$root
     }

     output <- list()
     output$LL <- find_limit(1 - tail_prob)
     output$UL <- find_limit(tail_prob)
     return(output)
}


# Confidence interval for d (standardized mean difference, two independent groups)
get_d_ci <- function(d, n1, n2, conf_level = .95) {
     if (length(d) != 1 || !is.finite(d)) {
          stop("A confidence interval for d could not be calculated because d is not a finite number. Check that the scores within the groups vary.", call. = FALSE)
     }
     n1 <- as.numeric(n1)
     n2 <- as.numeric(n2)
     d_to_t <- sqrt((n1 * n2) / (n1 + n2))
     t_value <- d * d_to_t
     t_limits <- get_nct_limits(t_value = t_value, df = n1 + n2 - 2, conf_level = conf_level)

     output <- list()
     output$LL <- t_limits$LL / d_to_t
     output$UL <- t_limits$UL / d_to_t
     return(output)
}


# Confidence interval for R2. df1 is the number of predictors and df2 the
# error degrees of freedom. With fixed predictors the interval comes from the
# noncentral F distribution; with random predictors it comes from Lee's
# (1971) approximation to the distribution of R2 (prob_R2_random). As in
# earlier versions, a lower limit that does not exist is reported as 0 and
# an upper limit that does not exist is reported as 1.
get_R2_ci <- function(R2, df1, df2, conf_level, random_predictors = FALSE) {
     N <- df1 + df2 + 1

     if (random_predictors == TRUE) {
          limits <- get_R2_limits_random(R2 = R2, N = N, number_predictors = df1, conf_level = conf_level)
          LL <- limits$LL
          UL <- limits$UL
     } else {
          F_value <- (R2 / df1) / ((1 - R2) / df2)
          F_limits <- get_ncf_limits(F_value = F_value, df1 = df1, df2 = df2, conf_level = conf_level)
          LL <- F_limits$LL / (F_limits$LL + N)
          UL <- F_limits$UL / (F_limits$UL + N)
     }

     if (is.na(LL)) {
          LL <- 0
     }

     if (is.na(UL)) {
          UL <- 1
     }

     output <- list()
     output$LL <- LL
     output$UL <- UL
     return(output)
}


# Probability of an R2 at or below the observed one when the population value
# is rho2 and the predictors are random (sampled) rather than fixed.
# Lee's (1971) approximation: R2 / (1 - R2) is treated as a scaled noncentral
# F whose scale (g), numerator df (nu) and noncentrality (lambda) are set
# from the first three cumulants of its numerator.
prob_R2_random <- function(R2, rho2, N, number_predictors) {
     df_total <- N - 1
     df_error <- N - number_predictors - 1
     F_scaled <- (R2 / (1 - R2)) * df_error
     if (rho2 == 0) {
          return(stats::pf(F_scaled / number_predictors, number_predictors, df_error))
     }
     gamma_sq <- 1 / (1 - rho2)
     phi <- df_total * (gamma_sq^(1:3) - 1) + number_predictors
     # equals sqrt(phi[2]^2 - phi[1] * phi[3]), written without the subtraction
     root_term <- (gamma_sq - 1) * sqrt(gamma_sq) * sqrt(df_total * df_error)
     g <- (phi[2] - root_term) / phi[1]
     nu <- (phi[2] - 2 * root_term) / g^2
     lambda <- root_term / g^2
     stats::pf(F_scaled / (nu * g), nu, df_error, ncp = lambda)
}


# Limits for the population R2 with random predictors. A limit that does not
# exist is returned as NA.
get_R2_limits_random <- function(R2, N, number_predictors, conf_level) {
     check_conf_level(conf_level)
     if (length(R2) != 1 || !is.finite(R2) || R2 < 0 || R2 >= 1) {
          stop("R2 must be a single number that is at least 0 and less than 1.", call. = FALSE)
     }
     if (!is.finite(N) || !is.finite(number_predictors) || number_predictors <= 0 || N - number_predictors - 1 <= 0) {
          stop("The degrees of freedom must be positive, finite numbers.", call. = FALSE)
     }
     tail_prob <- (1 - conf_level) / 2
     largest_rho2 <- 1 - 1e-9

     # Probability of an R2 at or below the observed one; falls as rho2 rises
     prob_below <- function(rho2) {
          prob_R2_random(R2, rho2, N, number_predictors)
     }
     prob_at_zero <- prob_below(0)

     find_limit <- function(target) {
          if (prob_at_zero <= target) {
               return(NA_real_)
          }
          prob_largest <- prob_below(largest_rho2)
          if (is.na(prob_largest)) {
               stop("A confidence limit could not be calculated for this R2.", call. = FALSE)
          }
          if (prob_largest >= target) {
               return(largest_rho2)
          }
          stats::uniroot(function(rho2) prob_below(rho2) - target,
                         lower = 0, upper = largest_rho2,
                         tol = 1e-10, maxiter = 1000)$root
     }

     output <- list()
     output$LL <- find_limit(1 - tail_prob)
     output$UL <- find_limit(tail_prob)
     return(output)
}
