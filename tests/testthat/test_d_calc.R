library(apaTables)
test_that("d is the mean difference over the pooled SD, positive in either order", {
     # means 3 and 5, each SD sqrt(2.5), so the pooled SD is sqrt(2.5)
     # and d = 2 / sqrt(2.5) = 1.2649...
     low <- c(1, 2, 3, 4, 5)
     high <- c(3, 4, 5, 6, 7)
     expect_equal(get_d_value(high, low), 2 / sqrt(2.5))
     expect_equal(get_d_value(low, high), 2 / sqrt(2.5))
})

test_that("d pools unequal SDs, weighting each by the degrees of freedom", {
     # n = 4 and 6; variances 5/3 and 3.5; pooled variance
     # (3 * 5/3 + 5 * 3.5) / 8 = 22.5 / 8; mean difference 4
     a <- c(1, 2, 3, 4)
     b <- c(4, 5, 6, 7, 8, 9)
     expect_equal(get_d_value(b, a), 4 / sqrt(22.5 / 8))
})
