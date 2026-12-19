test_that("a value exactly halfway rounds away from zero, as by hand", {
     expect_identical(apa_num(c(60.625, 66.875, 35.625), 2), c("60.63", "66.88", "35.63"))
     expect_identical(apa_num(c(-0.125, -60.625), 2), c("-0.13", "-60.63"))
     expect_identical(apa_num(c(0.0005, 0.0125), 3), c("0.001", "0.013"))
     # a half binary does not hold exactly
     expect_identical(apa_num(3.055, 2), "3.06")
     expect_identical(apa_num(123456789.125, 2), "123456789.13")
})

test_that("arithmetic noise in the last bits does not decide a half", {
     # 1978.125 as two routes through car::Anova() computed it
     expect_identical(apa_num(c(1978.1249999999991, 1978.1250000000014), 2), c("1978.13", "1978.13"))
     expect_identical(apa_num(123456789.125 * (1 - 1e-15), 2), "123456789.13")
})

test_that("a value that is not a half prints as sprintf() prints it, at any size", {
     not_halves <- c(0.12499999999, -0.12499999999, 12345678901234.56, 1234567890123.46,
                     (2^52 + 1) / 100, 45359022823395.2109375, 795185925257392.25)
     expect_identical(apa_num(not_halves, 2), sprintf("%.2f", not_halves))
     expect_identical(apa_num(37041875512804.8359375, 3), sprintf("%.3f", 37041875512804.8359375))
     # stored as ...6426.2441406250; times 100 it rounds to ...642624.5, a
     # half that is not in the value
     expect_identical(apa_num((2^50 + 0.5) / 100, 2), "11258999068426.24")
     withr::local_seed(1)
     x <- c(rnorm(5000, sd = 100), runif(5000), -runif(5000), rnorm(5000, sd = 1e6),
            runif(5000, 1e9, 1e15))
     for (digits in 0:3) {
          scaled <- abs(x) * 10^digits
          # clear of the half window, by twice its width; from 10^11 up
          # every value prints as sprintf() prints it
          away <- scaled >= 1e11 | abs(scaled - floor(scaled) - 0.5) > 2 * pmin(1e-13 * scaled, 1e-3)
          expect_identical(apa_num(x[away], digits), sprintf(paste0("%.", digits, "f"), x[away]))
     }
     expect_identical(apa_num(c(NA, NaN, Inf, -Inf, 0, -0.001), 2), sprintf("%.2f", c(NA, NaN, Inf, -Inf, 0, -0.001)))
})

test_that("no function formats a statistic with sprintf() directly", {
     # every printed statistic goes through apa_num(); a direct
     # sprintf("%1.2f", ...) would round a half the old way again
     ns <- asNamespace("apaTables")
     fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
     body_text <- vapply(fns, function(f) paste(deparse(f), collapse = "\n"), character(1))
     direct <- names(body_text)[grepl("sprintf\\(\"[^\"]*%1?\\.[23]f", body_text)]
     expect_identical(direct, character(0))
})

test_that("the same sum of squares prints the same in Type II and Type III tables", {
     withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
     model <- lm(attractiveness ~ gender * alcohol, data = goggles)
     ss <- function(type) {
          tb <- apa.aov.table(model, type = type)$table_body
          trimws(tb$SS[trimws(tb$Predictor) == "gender x alcohol"])
     }
     expect_identical(ss(3), "1978.13")
     expect_identical(ss(2), "1978.13")
})

test_that("a two-way table prints the goggles cell means as rounded by hand", {
     tb <- apa.2way.table(iv1 = gender, iv2 = alcohol, dv = attractiveness, data = goggles)$table_body
     # Female/None 60.625, Male/4 Pints 35.625, Male/None 66.875
     expect_identical(trimws(c(tb[3, 2], tb[4, 6], tb[4, 2])), c("60.63", "35.63", "66.88"))
})

test_that("counts and whole-number df never print in scientific notation", {
     withr::local_seed(3)
     n <- 1000001
     dat <- data.frame(x = rnorm(n))
     dat$y <- dat$x + rnorm(n)
     x <- apa.reg.table(lm(y ~ x, data = dat))
     expect_match(x$table_note, "N = 1000001.", fixed = TRUE)
     big <- data.frame(f = factor(rep(1:2, length.out = 100002)), y = rnorm(100002))
     tb <- apa.aov.table(lm(y ~ f, data = big))$table_body
     expect_identical(trimws(tb$df[trimws(tb$Predictor) == "Error"]), "100000")
})
