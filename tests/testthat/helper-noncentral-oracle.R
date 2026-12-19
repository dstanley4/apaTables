# Independent confidence limits for d and R2, used by test-table-values.R to
# check the intervals the tables print. They share no code with
# R/confidenceLimits.R and do not use the noncentral versions of pt() or
# pf(): the noncentral t probability integrates over its NORMAL component
# (the package integrates over the chi-square one), and the noncentral F
# probability is the Poisson mixture of central beta distributions.

# P(T <= t) for a noncentral t with df degrees of freedom and noncentrality
# delta. T = (Z + delta) / S, Z standard normal, S = sqrt(chisq_df / df).
oracle_pt <- function(t, df, delta) {
     if (t < 0) return(1 - oracle_pt(-t, df, -delta))
     if (t == 0) return(stats::pnorm(-delta))
     s_hi <- sqrt(stats::qchisq(1e-20, df, lower.tail = FALSE) / df)
     lo <- max(-delta, -9.5)
     hi <- min(9.5, -delta + t * s_hi)
     base <- stats::pnorm(-delta)
     if (hi <= lo) return(base)
     g <- function(z) stats::dnorm(z) * stats::pchisq(df * ((z + delta) / t)^2, df, lower.tail = FALSE)
     cuts <- seq(lo, hi, length.out = 13)
     parts <- vapply(seq_len(12), function(k) {
          stats::integrate(g, cuts[k], cuts[k + 1], rel.tol = 1e-12, abs.tol = 0,
                           subdivisions = 2000L, stop.on.error = FALSE)$value
     }, numeric(1))
     base + sum(parts)
}

oracle_d_ci <- function(d, n1, n2, conf = .95) {
     n1 <- as.numeric(n1)
     n2 <- as.numeric(n2)
     k <- sqrt(n1 * n2 / (n1 + n2))
     t <- d * k
     df <- n1 + n2 - 2
     a <- (1 - conf) / 2
     limit <- function(target) {
          f <- function(delta) oracle_pt(t, df, delta) - target
          w <- max(1, abs(t))
          lo <- t - w
          hi <- t + w
          for (i in 1:400) { if (f(lo) > 0) break; lo <- lo - w }
          for (i in 1:400) { if (f(hi) < 0) break; hi <- hi + w }
          stats::uniroot(f, lower = lo, upper = hi, tol = 1e-11, maxiter = 2000)$root
     }
     list(LL = limit(1 - a) / k, UL = limit(a) / k)
}

# P(F <= f) for a noncentral F, as a Poisson(lambda / 2) mixture of central
# beta distributions, summed over every term that can matter.
oracle_pf <- function(f, df1, df2, lambda) {
     x <- df1 * f / (df1 * f + df2)
     m <- lambda / 2
     j <- seq(max(0, floor(m - 15 * sqrt(m) - 30)), ceiling(m + 15 * sqrt(m) + 30))
     sum(stats::dpois(j, m) * stats::pbeta(x, df1 / 2 + j, df2 / 2))
}

# Fixed-predictors interval for R2 from the noncentral F; a lower limit that
# does not exist is 0 and an upper limit that does not exist is 1.
oracle_R2_ci <- function(R2, df1, df2, conf = .95) {
     f <- (R2 / df1) / ((1 - R2) / df2)
     N <- df1 + df2 + 1
     a <- (1 - conf) / 2
     at_zero <- oracle_pf(f, df1, df2, 0)
     limit <- function(target) {
          if (at_zero <= target) return(NA_real_)
          hi <- max(1, 2 * df1 * f)
          while (oracle_pf(f, df1, df2, hi) > target) hi <- 2 * hi
          stats::uniroot(function(l) oracle_pf(f, df1, df2, l) - target,
                         lower = 0, upper = hi, tol = 1e-11, maxiter = 2000)$root
     }
     LL <- limit(1 - a)
     UL <- limit(a)
     list(LL = if (is.na(LL)) 0 else LL / (LL + N),
          UL = if (is.na(UL)) 1 else UL / (UL + N))
}
