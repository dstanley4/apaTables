# Every number a table prints, checked against an independent computation:
# base R, car or afex for the estimates, and confint(), cor.test() or
# t.test() for the intervals. The R2 and d intervals come from
# oracle_R2_ci() and oracle_d_ci() in helper-noncentral-oracle.R, which
# share no code with the package. The sr2, delta R2 and partial eta-squared
# intervals have no base R equivalent; they come from get_deltaR2_ci() and
# get.ci.partial.eta.squared(), which test_deltaR2_ci.R and test_anova_ci.R
# check against published values, given R2 and F values computed here.
# Numbers are formatted with sprintf() and never with the formatting
# functions in apaTables, so a formatting fault cannot cancel itself out.

# The tables round a value exactly halfway between two printed values
# (1978.125 to two decimals) away from zero; test-number-rounding.R tests
# that rule. The data below have no such value, so these checks need no
# rule of their own for it, and this stops a test that meets one.
fmt <- function(x, digits = 2) {
     scaled <- abs(x) * 10^digits
     if (any(abs(scaled - floor(scaled) - 0.5) < 1e-6)) {
          stop("exactly halfway at ", digits, " decimals: ", x[abs(scaled - floor(scaled) - 0.5) < 1e-6][1])
     }
     sprintf(paste0("%.", digits, "f"), x)
}
no_zero <- function(s) sub("^(-?)0[.]", "\\1.", s)
stars <- function(p) ifelse(p < .01, "**", ifelse(p < .05, "*", ""))
brackets <- function(lower, upper, strip = FALSE) {
     lo <- fmt(lower)
     hi <- fmt(upper)
     if (strip) {
          lo <- no_zero(lo)
          hi <- no_zero(hi)
     }
     sprintf("[%s, %s]", lo, hi)
}
p_text <- function(p) ifelse(p < .001, "<.001", no_zero(fmt(p, 3)))
cell <- function(x) trimws(as.character(x))
pct <- function(level) sprintf("%d%%", round(level * 100))

# Checks every row of one regression block. rows are the table rows of
# the intercept and each coefficient, in coefficient order. Weights are
# honoured: the R2 without a coefficient comes from a weighted refit.
expect_reg_block <- function(tb, rows, model, with_beta = TRUE, level = .95) {
     mf <- stats::model.frame(model)
     y <- stats::model.response(mf)
     X <- stats::model.matrix(model)
     w <- stats::weights(model)
     if (is.null(w)) w <- rep(1, length(y))
     n <- nrow(mf)
     s <- summary(model)
     co <- stats::coef(s)
     ci <- stats::confint(model)
     R2 <- s$r.squared
     tss <- sum(w * (y - stats::weighted.mean(y, w))^2)
     if (with_beta) {
          std <- as.data.frame(scale(mf))
          std_model <- stats::lm(stats::formula(model), data = std)
          std_ci <- stats::confint(std_model)
     }
     unique_ci <- paste0("sr2_", pct(level), "_CI")
     for (k in seq_along(rows)) {
          r <- rows[k]
          expect_identical(cell(tb$b[r]), paste0(fmt(co[k, 1]), stars(co[k, 4])))
          expect_identical(cell(tb[r, "b_95%_CI"]), brackets(ci[k, 1], ci[k, 2]))
          if (k == 1) next
          # sr2: the drop in R2 when the column for this one coefficient
          # leaves the model
          reduced <- stats::lm.wfit(X[, -k, drop = FALSE], y, w)
          R2_without <- 1 - sum(w * reduced$residuals^2) / tss
          sr2 <- R2 - R2_without
          # no stars: the star on b in this row is the same t test
          expect_identical(cell(tb$sr2[r]), no_zero(fmt(sr2)))
          if (length(rows) > 2) {
               sr2_ci <- get_deltaR2_ci(R2_2 = R2, R2_1 = R2_without, n = n, conf_level = level)
               expect_identical(cell(tb[r, unique_ci]), brackets(sr2_ci$LL, sr2_ci$UL, strip = TRUE))
          }
          if (with_beta) {
               expect_identical(cell(tb$beta[r]), fmt(stats::coef(std_model)[k]))
               expect_identical(cell(tb[r, "beta_95%_CI"]), brackets(std_ci[k, 1], std_ci[k, 2]))
               rt <- stats::cor.test(y, mf[[k]])
               expect_identical(cell(tb$r[r]), paste0(no_zero(fmt(rt$estimate)), stars(rt$p.value)))
          }
     }
     f <- s$fstatistic
     fit_p <- stats::pf(f[1], f[2], f[3], lower.tail = FALSE)
     last <- max(rows)
     expect_identical(cell(tb$Fit[last + 1]), paste0("R2 = ", no_zero(fmt(R2, 3)), stars(fit_p)))
     R2_ci <- oracle_R2_ci(R2 = R2, df1 = f[[2]], df2 = f[[3]], conf = level)
     ci_text <- sprintf("%s CI [%s, %s]", pct(level), no_zero(fmt(R2_ci$LL)), no_zero(fmt(R2_ci$UL)))
     expect_identical(cell(tb$Fit[last + 2]), ci_text)
     # one predictor: the unique share is the whole R2, with the R2 interval
     if (length(rows) == 2) {
          expect_identical(cell(tb[rows[2], unique_ci]),
                           brackets(R2_ci$LL, R2_ci$UL, strip = TRUE))
     }
}

# Checks a table of nested blocks: every block, and each change in R2
# against the block before it (not against the first block).
expect_reg_blocks <- function(x, models, level = .95) {
     tb <- x$table_body
     starts <- match(paste("Model", seq_along(models)), cell(tb$Predictor))
     expect_false(anyNA(starts))
     for (i in seq_along(models)) {
          rows <- starts[i] + seq_along(stats::coef(models[[i]]))
          expect_identical(cell(tb$Predictor[rows]), names(stats::coef(models[[i]])))
          expect_reg_block(tb, rows = rows, model = models[[i]], level = level)
          change_row <- max(rows) + 1
          if (i == 1) {
               expect_identical(cell(tb$Difference[change_row + 0:1]), c("", ""))
               next
          }
          R2_1 <- summary(models[[i - 1]])$r.squared
          R2_2 <- summary(models[[i]])$r.squared
          change_p <- anova(models[[i - 1]], models[[i]])$`Pr(>F)`[2]
          expect_identical(cell(tb$Difference[change_row]),
                           paste0("Delta R2 = ", no_zero(fmt(R2_2 - R2_1, 3)), stars(change_p)))
          change_ci <- get_deltaR2_ci(R2_2 = R2_2, R2_1 = R2_1, n = nobs(models[[i]]), conf_level = level)
          expect_identical(cell(tb$Difference[change_row + 1]),
                           sprintf("%s CI [%s, %s]", pct(level), no_zero(fmt(change_ci$LL)), no_zero(fmt(change_ci$UL))))
     }
     expect_match(x$table_note, sprintf("N = %d.", nobs(models[[1]])), fixed = TRUE)
}

test_that("a regression table prints the values lm(), confint() and cor.test() give", {
     model <- lm(sales ~ adverts + airplay + attract, data = album)
     x <- apa.reg.table(model)
     tb <- x$table_body
     expect_identical(cell(tb$Predictor[1:4]), c("(Intercept)", "adverts", "airplay", "attract"))
     expect_reg_block(tb, rows = 1:4, model = model)
     expect_match(x$table_note, "N = 200.", fixed = TRUE)
})

test_that("a regression table prints one star, two stars or none as p requires, with missing data", {
     # p = .93, .013 and .0018 for disp, hp and wt, so each star band is
     # used; two missing hp values leave 30 of 32 cases
     cars <- mtcars
     cars$hp[c(3, 9)] <- NA
     model <- lm(mpg ~ disp + hp + wt, data = cars)
     p <- coef(summary(model))[-1, 4]
     expect_true(any(p < .01) && any(p >= .01 & p < .05) && any(p > .05))
     x <- apa.reg.table(model)
     expect_identical(cell(x$table_body$Predictor[1:4]), c("(Intercept)", "disp", "hp", "wt"))
     expect_reg_block(x$table_body, rows = 1:4, model = model)
     expect_match(x$table_note, "N = 30.", fixed = TRUE)
})

test_that("a table of three blocks prints each change in R2 from the block before", {
     block1 <- lm(sales ~ adverts, data = album)
     block2 <- lm(sales ~ adverts + airplay, data = album)
     block3 <- lm(sales ~ adverts + airplay + attract, data = album)
     expect_reg_blocks(apa.reg.table(block1, block2, block3), list(block1, block2, block3))
})

test_that("a table of blocks at a 90% level prints 90% intervals for sr2, R2 and the change in R2", {
     block1 <- lm(sales ~ adverts, data = album)
     block2 <- lm(sales ~ adverts + airplay + attract, data = album)
     x <- apa.reg.table(block1, block2, prop.var.conf.level = .90)
     expect_reg_blocks(x, list(block1, block2), level = .90)
})

test_that("a regression table with a factor prints b and sr2 for each dummy column", {
     withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
     cars <- transform(mtcars, cyl = factor(cyl))
     model <- lm(mpg ~ wt + cyl, data = cars)
     tb <- apa.reg.table(model)$table_body
     expect_identical(cell(tb$Predictor[1:4]), c("(Intercept)", "wt", "cyl6", "cyl8"))
     expect_false(any(c("beta", "r") %in% names(tb)))
     expect_reg_block(tb, rows = 1:4, model = model, with_beta = FALSE)
})

test_that("a weighted regression table prints the weighted b, sr2 and R2", {
     model <- lm(sales ~ adverts + airplay + attract, data = album, weights = rep(1:2, 100))
     tb <- apa.reg.table(model)$table_body
     expect_false(any(c("beta", "r") %in% names(tb)))
     expect_reg_block(tb, rows = 1:4, model = model, with_beta = FALSE)
})

test_that("a correlation table prints the values cor.test() gives, with missing data", {
     dat <- attitude[, 1:4]
     dat$rating[c(2, 5)] <- NA
     dat$learning[7] <- NA
     x <- apa.cor.table(dat)
     tb <- x$table_body
     for (i in seq_along(dat)) {
          r0 <- which(cell(tb[, "Variable"]) == paste0(i, ". ", names(dat)[i]))
          v <- dat[[i]]
          expect_identical(cell(tb[r0, "N"]), as.character(sum(!is.na(v))))
          expect_identical(cell(tb[r0, "M"]), fmt(mean(v, na.rm = TRUE)))
          expect_identical(cell(tb[r0, "SD"]), fmt(sd(v, na.rm = TRUE)))
          for (j in seq_len(i - 1)) {
               rt <- cor.test(v, dat[[j]])
               col <- as.character(j)
               expect_identical(cell(tb[r0, col]), paste0(no_zero(fmt(rt$estimate)), stars(rt$p.value)))
               expect_identical(cell(tb[r0 + 1, col]), brackets(rt$conf.int[1], rt$conf.int[2], strip = TRUE))
               p_line <- if (rt$p.value < .001) "p < .001" else paste0("p = ", no_zero(fmt(rt$p.value, 3)))
               expect_identical(cell(tb[r0 + 2, col]), p_line)
          }
     }
     pair_n <- combn(ncol(dat), 2, function(ix) sum(complete.cases(dat[, ix])))
     expect_match(x$table_note, sprintf("n ranged from %d to %d", min(pair_n), max(pair_n)), fixed = TRUE)
})

test_that("a d table prints the pooled-SD d and the noncentral t interval for it", {
     # one case dropped, so the groups differ in size and the pooled SD
     # has to weight each variance by the degrees of freedom
     dat <- viagra[-1, ]
     tb <- apa.d.table(iv = dose, dv = libido, data = dat)$table_body
     groups <- split(dat$libido, dat$dose)
     for (i in seq_along(groups)) {
          r0 <- which(cell(tb[, "Variable"]) == paste0(i, ". ", names(groups)[i]))
          g <- groups[[i]]
          expect_identical(cell(tb[r0, "n"]), as.character(length(g)))
          expect_identical(cell(tb[r0, "M"]), fmt(mean(g)))
          expect_identical(cell(tb[r0, "SD"]), fmt(sd(g)))
          for (j in seq_len(i - 1)) {
               h <- groups[[j]]
               n1 <- length(g)
               n2 <- length(h)
               pooled_sd <- sqrt(((n1 - 1) * var(g) + (n2 - 1) * var(h)) / (n1 + n2 - 2))
               d <- abs(mean(g) - mean(h)) / pooled_sd
               d_ci <- oracle_d_ci(d = d, n1 = n1, n2 = n2)
               col <- as.character(j)
               expect_identical(cell(tb[r0, col]), fmt(d))
               expect_identical(cell(tb[r0 + 1, col]), brackets(d_ci$LL, d_ci$UL))
          }
     }
})

test_that("a one-way table prints means, SDs and t.test() intervals for unequal groups with missing values", {
     dat <- viagra
     dat$libido[c(1, 2, 12)] <- NA
     tb <- apa.1way.table(iv = dose, dv = libido, data = dat, show.conf.interval = TRUE)$table_body
     groups <- lapply(split(dat$libido, dat$dose), function(g) g[!is.na(g)])
     expect_identical(cell(tb$dose), names(groups))
     expect_identical(cell(tb$n), c("3", "5", "4"))
     expect_identical(cell(tb$n), as.character(lengths(groups, use.names = FALSE)))
     expect_identical(cell(tb$M), fmt(vapply(groups, mean, numeric(1), USE.NAMES = FALSE)))
     expect_identical(cell(tb$SD), fmt(vapply(groups, sd, numeric(1), USE.NAMES = FALSE)))
     t_ci <- vapply(groups, function(g) t.test(g)$conf.int, numeric(2))
     expect_identical(cell(tb[["M_95%_CI"]]), brackets(t_ci[1, ], t_ci[2, ]))
})

test_that("a two-way table prints cell and marginal means and SDs, dropping a case with a missing value", {
     # disp, not mpg: two mpg cell means are exact halves (19.125, 15.050)
     cars <- transform(mtcars, cyl = factor(cyl), am = factor(am, labels = c("auto", "manual")))
     cars$disp[1] <- NA
     tb <- apa.2way.table(iv1 = cyl, iv2 = am, dv = disp, data = cars, show.marginal.means = TRUE)$table_body
     used <- cars[!is.na(cars$disp), ]
     cell_m <- with(used, tapply(disp, list(cyl, am), mean))
     cell_sd <- with(used, tapply(disp, list(cyl, am), sd))
     # rows 3-5 are the cyl levels and row 6 the column margins; each am
     # level takes an M and an SD column, the row margins the last two
     expect_identical(cell(tb[3:5, 1]), rownames(cell_m))
     for (j in 1:2) {
          expect_identical(cell(tb[3:5, 2 * j]), fmt(cell_m[, j]))
          expect_identical(cell(tb[3:5, 2 * j + 1]), fmt(cell_sd[, j]))
          expect_identical(cell(tb[6, 2 * j]), fmt(mean(used$disp[used$am == colnames(cell_m)[j]])))
          expect_identical(cell(tb[6, 2 * j + 1]), fmt(sd(used$disp[used$am == colnames(cell_m)[j]])))
     }
     expect_identical(cell(tb[3:5, 6]), fmt(as.vector(with(used, tapply(disp, cyl, mean)))))
     expect_identical(cell(tb[3:5, 7]), fmt(as.vector(with(used, tapply(disp, cyl, sd)))))
})

test_that("a two-way table with intervals prints the t.test() interval for each cell", {
     cars <- transform(mtcars, cyl = factor(cyl), am = factor(am, labels = c("auto", "manual")))
     tb <- apa.2way.table(iv1 = cyl, iv2 = am, dv = disp, data = cars, show.conf.interval = TRUE)$table_body
     for (a in levels(cars$am)) {
          first <- which(cell(tb[, 1]) == paste0("am:", a)) + 2
          rows <- first:(first + 2)
          expect_identical(cell(tb[rows, 1]), levels(cars$cyl))
          scores <- split(cars$disp[cars$am == a], cars$cyl[cars$am == a])
          expect_identical(cell(tb$M[rows]), fmt(vapply(scores, mean, numeric(1), USE.NAMES = FALSE)))
          expect_identical(cell(tb$SD[rows]), fmt(vapply(scores, sd, numeric(1), USE.NAMES = FALSE)))
          t_ci <- vapply(scores, function(g) t.test(g)$conf.int, numeric(2))
          expect_identical(cell(tb[rows, "M_95%_CI"]), brackets(t_ci[1, ], t_ci[2, ]))
     }
})

# Checks an ANOVA table, Type III and Type II, against car::Anova(). The
# Type III reference is the model refitted with sum-to-zero coding for
# every factor: the same call, so the same data, weights and cases,
# evaluated where the model was fitted.
expect_aov_table <- function(model, factors, conf_level = .90) {
     refit <- stats::getCall(model)
     refit$contrasts <- stats::setNames(as.list(rep("contr.sum", length(factors))), factors)
     sum_coded <- eval(refit, environment(stats::formula(model)))
     ci_col <- sprintf("CI_%d_partial_eta2", round(conf_level * 100))
     for (type in c(3, 2)) {
          ref <- as.data.frame(car::Anova(if (type == 3) sum_coded else model, type = type))
          tb <- apa.aov.table(model, type = type, conf.level = conf_level)$table_body
          terms <- setdiff(rownames(ref), "Residuals")
          expect_identical(cell(tb$Predictor), c(gsub(":", " x ", terms), "Error"))
          error_df <- ref["Residuals", "Df"]
          for (term in terms) {
               r <- which(cell(tb$Predictor) == gsub(":", " x ", term))
               ss <- ref[term, "Sum Sq"]
               df <- ref[term, "Df"]
               f_value <- ref[term, "F value"]
               expect_identical(cell(tb$SS[r]), fmt(ss))
               expect_identical(cell(tb$df[r]), as.character(df))
               expect_identical(cell(tb$MS[r]), fmt(ss / df))
               expect_identical(cell(tb$F[r]), fmt(f_value))
               expect_identical(cell(tb$p[r]), p_text(ref[term, "Pr(>F)"]))
               if (term == "(Intercept)") next
               expect_identical(cell(tb$partial_eta2[r]), no_zero(fmt(ss / (ss + ref["Residuals", "Sum Sq"]))))
               eta_ci <- get.ci.partial.eta.squared(F.value = f_value, df1 = df, df2 = error_df, conf.level = conf_level)
               expect_identical(cell(tb[[ci_col]][r]), brackets(eta_ci$LL, eta_ci$UL, strip = TRUE))
          }
          r <- which(cell(tb$Predictor) == "Error")
          expect_identical(cell(tb$SS[r]), fmt(ref["Residuals", "Sum Sq"]))
          expect_identical(cell(tb$df[r]), as.character(error_df))
          expect_identical(cell(tb$MS[r]), fmt(ref["Residuals", "Sum Sq"] / error_df))
     }
}

test_that("an ANOVA table prints what car::Anova() gives, Type III and Type II, unbalanced", {
     # fitted the way a user would, with the default coding
     withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
     cars <- transform(mtcars, cyl = factor(cyl), am = factor(am))
     expect_aov_table(lm(mpg ~ cyl * am, data = cars), factors = c("cyl", "am"))
})

test_that("an ANOVA table with weights, missing values and a covariate prints what car::Anova() gives", {
     withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
     cars <- transform(mtcars, cyl = factor(cyl), am = factor(am))
     cars$mpg[c(4, 20)] <- NA
     model <- lm(mpg ~ wt + cyl * am, data = cars, weights = rep(c(1, 2), 16))
     expect_aov_table(model, factors = c("cyl", "am"), conf_level = .95)
})

test_that("an ANOVA table prints <.001 for a p from .0005 up to .001", {
     withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
     withr::local_seed(10)
     dat <- data.frame(id = 1:30, g = factor(rep(1:3, each = 10)))
     dat$y <- rnorm(30) + 0.55 * (as.numeric(dat$g) - 1)
     model <- lm(y ~ g, data = dat)
     p <- car::Anova(model, type = 2)["g", "Pr(>F)"]
     expect_true(p >= .0005 && p < .001)
     expect_aov_table(model, factors = "g")
     skip_if_not_installed("afex")
     fit <- suppressMessages(afex::aov_ez("id", "y", dat, between = "g"))
     expect_identical(cell(apa.afex.table(fit)$table_body$p), "<.001")
})

test_that("an afex table prints what anova() in afex gives, for each correction", {
     skip_if_not_installed("afex")
     # the correction is passed to both sides, so a global afex setting
     # cannot change the reference
     check_afex <- function(fit, within, correction) {
          ref <- as.data.frame(anova(fit, es = "ges", correction = correction))
          tb <- apa.afex.table(fit, correction = correction)$table_body
          expect_identical(cell(tb$Predictor), gsub(":", " x ", rownames(ref)))
          df_text <- function(x) if (within) fmt(x) else as.character(x)
          expect_identical(cell(tb$df_num), df_text(ref[["num Df"]]))
          expect_identical(cell(tb$df_den), df_text(ref[["den Df"]]))
          expect_identical(cell(tb$MSE), fmt(ref$MSE))
          expect_identical(cell(tb$F), fmt(ref$F))
          expect_identical(cell(tb$p), p_text(ref[["Pr(>F)"]]))
          expect_identical(cell(tb$ges), no_zero(fmt(ref$ges)))
     }
     between <- afex::aov_ez("participant", "attractiveness", goggles, between = c("gender", "alcohol"))
     check_afex(between, within = FALSE, correction = "GG")
     # the epsilon column is tested in test-apa-afex-table.R
     afex_data <- new.env()
     utils::data("obk.long", package = "afex", envir = afex_data)
     mixed <- afex::aov_ez("id", "value", afex_data$obk.long, between = "treatment", within = "phase",
                           fun_aggregate = mean)
     for (correction in c("GG", "HF", "none")) {
          check_afex(mixed, within = TRUE, correction = correction)
     }
})
