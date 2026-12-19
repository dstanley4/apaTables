# Reference values in this file were calculated independently of the package
# code and without the noncentral versions of pf() and pt(): the noncentral F
# as a Poisson mixture of central beta distributions, and the noncentral t by
# integrating over its normal component.
#
# R/confidenceLimits.R is the same file as in apaTables 2.0.9 and
# predictionInterval 1.0.1; keep the three copies, and these tests, in step.

test_that("Limits for the noncentrality parameter match independent values", {
     limits <- get_ncf_limits(F_value=6, df1=1, df2=42, conf_level=.90)
     expect_equal(limits$LL, 0.5210038, tolerance=1e-6)
     expect_equal(limits$UL, 17.1210055, tolerance=1e-6)

     limits <- get_ncf_limits(F_value=2.65, df1=6, df2=42, conf_level=.90)
     expect_equal(limits$LL, 0.8699731, tolerance=1e-6)
     expect_equal(limits$UL, 27.2904037, tolerance=1e-6)

     limits <- get_ncf_limits(F_value=10, df1=2, df2=100, conf_level=.95)
     expect_equal(limits$LL, 5.0397204, tolerance=1e-6)
     expect_equal(limits$UL, 41.2883188, tolerance=1e-6)

     #fractional df (sphericity corrections)
     limits <- get_ncf_limits(F_value=5.1, df1=1.37, df2=24.6, conf_level=.90)
     expect_equal(limits$LL, 0.4863720, tolerance=1e-6)
     expect_equal(limits$UL, 18.6767467, tolerance=1e-6)
})

test_that("A limit that does not exist is returned as NA", {
     #lower limit does not exist
     limits <- get_ncf_limits(F_value=1.5, df1=3, df2=16, conf_level=.90)
     expect_true(is.na(limits$LL))
     expect_equal(limits$UL, 12.1437574, tolerance=1e-6)

     #neither limit exists
     limits <- get_ncf_limits(F_value=0.09, df1=3, df2=40, conf_level=.90)
     expect_true(is.na(limits$LL))
     expect_true(is.na(limits$UL))
})

test_that("get.ci.partial.eta.squared conventions when a limit does not exist", {
     ci <- get.ci.partial.eta.squared(F.value=0.09, df1=3, df2=40, conf.level=.90)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 1)

     #a small lower limit that exists is returned
     ci <- get.ci.partial.eta.squared(F.value=2.5, df1=10, df2=16, conf.level=.90)
     expect_true(ci$LL > .0009)
     expect_true(ci$LL < .0010)

     #infinite error df
     ci <- get.ci.partial.eta.squared(F.value=3, df1=2, df2=Inf, conf.level=.90)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 0)
})

test_that("An essentially perfect fit returns limits of 1 without delay", {
     #pf() never returns when given a noncentrality beyond about 1.8e16.
     #Stop here, before the calls below, if that protection has been changed.
     expect_true(ncf_largest_noncentrality <= 1e15)
     if (ncf_largest_noncentrality > 1e15) {
          stop("ncf_largest_noncentrality is too large; the calls below would not return")
     }

     #noncentrality limits: df1 * (F * qchisq(p, df2) / df2 - 1)
     limits <- get_ncf_limits(F_value=1e17, df1=1, df2=42, conf_level=.90)
     expect_equal(limits$LL, 6.7009642e16, tolerance=1e-6)
     expect_equal(limits$UL, 1.3839057e17, tolerance=1e-6)

     #a very large df1 with an ordinary F: 1 - df2 / (F * qchisq(p, df2))
     ci <- get.ci.partial.eta.squared(F.value=3, df1=1e15, df2=42, conf.level=.90)
     expect_equal(ci$LL, 0.5025591, tolerance=1e-6)
     expect_equal(ci$UL, 0.7591358, tolerance=1e-6)

     #infinite error df
     ci <- get.ci.partial.eta.squared(F.value=1e16, df1=1, df2=Inf, conf.level=.90)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 0)

     ci <- get.ci.partial.eta.squared(F.value=1e17, df1=1, df2=42, conf.level=.90)
     expect_true(ci$LL <= ci$UL)
     expect_true(1 - ci$LL < 1e-12)
     expect_true(ci$UL <= 1)

     ci <- get.ci.partial.eta.squared(F.value=1e300, df1=3, df2=20, conf.level=.90)
     expect_equal(ci$LL, 1)
     expect_equal(ci$UL, 1)

     ci <- get_R2_ci(R2=1 - 1e-14, df1=3, df2=96, conf_level=.95)
     expect_true(ci$LL <= ci$UL)
     expect_true(1 - ci$LL < 1e-12)
})

test_that("Invalid input to the partial eta-squared interval gives an error", {
     expect_error(get.ci.partial.eta.squared(F.value=6, df1=1, df2=42, conf.level=95))
     expect_error(get.ci.partial.eta.squared(F.value=6, df1=1, df2=42, conf.level=1))
     expect_error(get.ci.partial.eta.squared(F.value=6, df1=1, df2=42, conf.level=0))
     expect_error(get.ci.partial.eta.squared(F.value=6, df1=1, df2=42, conf.level=-.5))
     expect_error(get.ci.partial.eta.squared(F.value=-1, df1=1, df2=42))
     expect_error(get.ci.partial.eta.squared(F.value=NA, df1=1, df2=42))
     expect_error(get.ci.partial.eta.squared(F.value=Inf, df1=1, df2=42))
     expect_error(get.ci.partial.eta.squared(F.value=c(1, 2), df1=1, df2=42))
     expect_error(get.ci.partial.eta.squared(F.value=6, df1=0, df2=42))
     expect_error(get.ci.partial.eta.squared(F.value=6, df1=1, df2=NA))
})


test_that("Interval matches independent values", {
     ci <- get_d_ci(d=0.5, n1=20, n2=20)
     expect_equal(ci$LL, -0.1330181, tolerance=1e-6)
     expect_equal(ci$UL, 1.1266613, tolerance=1e-6)

     ci <- get_d_ci(d=1.2, n1=15, n2=30)
     expect_equal(ci$LL, 0.5246049, tolerance=1e-6)
     expect_equal(ci$UL, 1.8633919, tolerance=1e-6)

     ci <- get_d_ci(d=0, n1=10, n2=10)
     expect_equal(ci$LL, -0.8765225, tolerance=1e-6)
     expect_equal(ci$UL, 0.8765225, tolerance=1e-6)

     ci <- get_d_ci(d=2.5, n1=8, n2=8)
     expect_equal(ci$LL, 1.1343061, tolerance=1e-6)
     expect_equal(ci$UL, 3.8183402, tolerance=1e-6)
})

test_that("Interval is correct when the noncentrality is beyond the range of pt()", {
     #t = 40
     ci <- get_d_ci(d=0.8, n1=5000, n2=5000)
     expect_equal(ci$LL, 0.7592440, tolerance=1e-6)
     expect_equal(ci$UL, 0.8407188, tolerance=1e-6)

     #t = 38.7
     ci <- get_d_ci(d=5, n1=120, n2=120)
     expect_equal(ci$LL, 4.4832367, tolerance=1e-6)
     expect_equal(ci$UL, 5.5138340, tolerance=1e-6)

     #t = 80
     ci <- get_d_ci(d=1.6, n1=5000, n2=5000)
     expect_equal(ci$LL, 1.5549317, tolerance=1e-6)
     expect_equal(ci$UL, 1.6450067, tolerance=1e-6)

     #t = 37.5, upper limit beyond 37.62
     ci <- get_d_ci(d=3.75, n1=200, n2=200)
     expect_equal(ci$LL, 3.4231396, tolerance=1e-6)
     expect_equal(ci$UL, 4.0750036, tolerance=1e-6)

     #t = 39.1 with a very large df, where pt() returns 1
     ci <- get_d_ci(d=0.35, n1=25000, n2=25000)
     expect_equal(ci$LL, 0.3323341, tolerance=1e-6)
     expect_equal(ci$UL, 0.3676624, tolerance=1e-6)

     ci <- get_d_ci(d=10, n1=50, n2=50)
     expect_equal(ci$LL, 8.5454194, tolerance=1e-6)
     expect_equal(ci$UL, 11.4487060, tolerance=1e-6)

     #small groups, t = 20, upper limit beyond 37.62
     ci <- get_d_ci(d=20, n1=2, n2=2)
     expect_equal(ci$LL, 3.0291006, tolerance=1e-6)
     expect_equal(ci$UL, 38.4958055, tolerance=1e-6)
})

test_that("pt() and numerical integration agree where both can be used", {
     pt_prob <- function(t_value, df, delta) {
          suppressWarnings(stats::pt(t_value, df, ncp=delta))
     }
     limits_pt       <- solve_nct_limits(t_value=20, df=98, conf_level=.95, prob_t_below=pt_prob)
     limits_integral <- solve_nct_limits(t_value=20, df=98, conf_level=.95, prob_t_below=prob_t_below_integral)
     expect_equal(limits_pt$LL, limits_integral$LL, tolerance=1e-7)
     expect_equal(limits_pt$UL, limits_integral$UL, tolerance=1e-7)

     limits_pt       <- solve_nct_limits(t_value=2.2, df=6, conf_level=.95, prob_t_below=pt_prob)
     limits_integral <- solve_nct_limits(t_value=2.2, df=6, conf_level=.95, prob_t_below=prob_t_below_integral)
     expect_equal(limits_pt$LL, limits_integral$LL, tolerance=1e-7)
     expect_equal(limits_pt$UL, limits_integral$UL, tolerance=1e-7)
})

test_that("Numerical integration handles a t of zero and a negative t", {
     expect_equal(prob_t_below_integral(t_value=0, df=10, delta=0.7), stats::pnorm(-0.7))

     #independent values (integral over the normal component)
     expect_equal(prob_t_below_integral(t_value=2, df=10, delta=1), 0.8076115625, tolerance=1e-8)
     expect_equal(prob_t_below_integral(t_value=-2, df=10, delta=-1), 0.1923884375, tolerance=1e-8)
     expect_equal(prob_t_below_integral(t_value=45, df=198, delta=44), 0.6465719464, tolerance=1e-8)
     expect_equal(prob_t_below_integral(t_value=-45, df=198, delta=-44), 0.3534280536, tolerance=1e-8)

     #limits for a negative t mirror those for a positive t
     limits_positive <- get_nct_limits(t_value=40, df=9998, conf_level=.95)
     limits_negative <- get_nct_limits(t_value=-40, df=9998, conf_level=.95)
     expect_equal(limits_negative$LL, -limits_positive$UL, tolerance=1e-8)
     expect_equal(limits_negative$UL, -limits_positive$LL, tolerance=1e-8)
})

test_that("Large group sizes stored as integers do not overflow", {
     ci_integer <- get_d_ci(d=0.3, n1=50000L, n2=50000L)
     ci_double  <- get_d_ci(d=0.3, n1=50000, n2=50000)
     expect_equal(ci_integer$LL, ci_double$LL)
     expect_equal(ci_integer$UL, ci_double$UL)
     expect_true(ci_integer$LL < 0.3)
     expect_true(ci_integer$UL > 0.3)
})

test_that("Invalid input to the d interval gives an error", {
     expect_error(get_d_ci(d=Inf, n1=5, n2=5))
     expect_error(get_d_ci(d=NaN, n1=5, n2=5))
     expect_error(get_d_ci(d=0.5, n1=20, n2=20, conf_level=95))
     expect_error(get_nct_limits(t_value=2, df=0, conf_level=.95))
     expect_error(get_nct_limits(t_value=Inf, df=10, conf_level=.95))
     #scores that are constant apart from rounding error
     expect_error(get_d_ci(d=1e16, n1=3, n2=3), "could not be calculated")
})

test_that("apa.d.table stops when two groups have no variability", {
     constant_groups <- data.frame(condition=factor(rep(c("control","treatment"), each=4)),
                                   score=rep(c(1,5), each=4))
     expect_error(apa.d.table(iv=condition, dv=score, data=constant_groups), "scores within the groups vary")
})


test_that("Fixed predictors interval matches independent values", {
     ci <- get_R2_ci(R2=.30, df1=3, df2=96, conf_level=.95)
     expect_equal(ci$LL, 0.14019886, tolerance=1e-6)
     expect_equal(ci$UL, 0.41526005, tolerance=1e-6)

     ci <- get_R2_ci(R2=.50, df1=5, df2=194, conf_level=.90)
     expect_equal(ci$LL, 0.40794995, tolerance=1e-6)
     expect_equal(ci$UL, 0.55507695, tolerance=1e-6)

     #lower limit does not exist
     ci <- get_R2_ci(R2=.10, df1=2, df2=50, conf_level=.90)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 0.22034491, tolerance=1e-6)

     ci <- get_R2_ci(R2=.02, df1=5, df2=100, conf_level=.95)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 0.04509450, tolerance=1e-6)
})

test_that("R2 conventions when a limit does not exist", {
     #neither limit exists
     ci <- get_R2_ci(R2=.008, df1=5, df2=100, conf_level=.95)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 1)

     ci <- get_R2_ci(R2=.008, df1=5, df2=100, conf_level=.95, random_predictors=TRUE)
     expect_equal(ci$LL, 0)
     expect_equal(ci$UL, 1)
})

test_that("Random predictors interval at and near a perfect fit", {
     expect_error(get_R2_ci(R2=1, df1=3, df2=96, conf_level=.95, random_predictors=TRUE))
     expect_error(get_R2_ci(R2=.30, df1=3, df2=96, conf_level=95, random_predictors=TRUE))

     ci <- get_R2_ci(R2=1 - 1e-12, df1=3, df2=96, conf_level=.95, random_predictors=TRUE)
     expect_true(ci$LL > .999999)
     expect_true(ci$UL > .999999)
     expect_true(ci$LL <= ci$UL)
     expect_true(ci$UL <= 1)
})

test_that("Random predictors interval matches MBESS 5.0.1 (Lee, 1971, approximation)", {
     #MBESS stops its search at a tolerance of 1e-05, so agreement is to 4 decimals
     ci <- get_R2_ci(R2=.30, df1=3, df2=96, conf_level=.95, random_predictors=TRUE)
     expect_true(abs(ci$LL - 0.137879) < .0002)
     expect_true(abs(ci$UL - 0.436646) < .0002)

     ci <- get_R2_ci(R2=.50, df1=5, df2=194, conf_level=.95, random_predictors=TRUE)
     expect_true(abs(ci$LL - 0.383576) < .0002)
     expect_true(abs(ci$UL - 0.583679) < .0002)

     ci <- get_R2_ci(R2=.80, df1=8, df2=41, conf_level=.90, random_predictors=TRUE)
     expect_true(abs(ci$LL - 0.634765) < .0002)
     expect_true(abs(ci$UL - 0.847533) < .0002)

     #lower limit does not exist
     ci <- get_R2_ci(R2=.10, df1=2, df2=50, conf_level=.90, random_predictors=TRUE)
     expect_equal(ci$LL, 0)
     expect_true(abs(ci$UL - 0.235520) < .0002)

     ci <- get_R2_ci(R2=.02, df1=5, df2=100, conf_level=.95, random_predictors=TRUE)
     expect_equal(ci$LL, 0)
     expect_true(abs(ci$UL - 0.046266) < .0002)
})

test_that("Random predictors limits place the observed R2 at the required percentiles", {
     ci <- get_R2_ci(R2=.30, df1=3, df2=96, conf_level=.95, random_predictors=TRUE)
     expect_equal(prob_R2_random(R2=.30, rho2=ci$LL, N=100, number_predictors=3), .975, tolerance=1e-7)
     expect_equal(prob_R2_random(R2=.30, rho2=ci$UL, N=100, number_predictors=3), .025, tolerance=1e-7)

     #with no effect in the population R2 follows the central F distribution
     expect_equal(prob_R2_random(R2=.30, rho2=0, N=100, number_predictors=3),
                  stats::pf((.30/3)/(.70/96), 3, 96))
})

test_that("Random predictors interval is wider than the fixed predictors interval", {
     ci_fixed  <- get_R2_ci(R2=.30, df1=3, df2=96, conf_level=.95)
     ci_random <- get_R2_ci(R2=.30, df1=3, df2=96, conf_level=.95, random_predictors=TRUE)
     expect_true(ci_random$LL < ci_fixed$LL)
     expect_true(ci_random$UL > ci_fixed$UL)
})

test_that("The random predictors setting reaches the R2 interval", {
     blk <- lm(sales ~ adverts + airplay, data=album)

     block_fixed  <- apa_single_block(blk, is_random_predictors=FALSE, prop_var_conf_level=.95)
     block_random <- apa_single_block(blk, is_random_predictors=TRUE, prop_var_conf_level=.95)

     num_row <- dim(block_fixed$model_details_txt)[1]
     expect_equal(block_fixed$model_details_txt$summary[num_row-1], "95% CI [.55, .69]")
     expect_equal(block_random$model_details_txt$summary[num_row-1], "95% CI [.54, .70]")
})
