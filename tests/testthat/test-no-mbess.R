library(apaTables)

# The confidence intervals for d values, R-squared and partial eta-squared
# are calculated within apaTables (R/confidenceLimits.R, the same code as
# apaTables 2.0.9). MBESS, which used to calculate them, depends on sem and
# mi, and CRAN once scheduled mi for archiving. These tests fail if MBESS
# comes back as a dependency or a call to it reappears in the package code.

test_that("MBESS is not a dependency", {
  fields <- utils::packageDescription("apaTables", fields = c("Depends", "Imports", "Suggests", "LinkingTo"))
  pkgs <- unlist(lapply(fields[!is.na(fields)], function(field) trimws(sub("\\(.*", "", strsplit(field, ",")[[1]]))))
  expect_true("stats" %in% pkgs)
  expect_false("MBESS" %in% pkgs)
})

test_that("no function in the package calls MBESS", {
  ns <- asNamespace("apaTables")
  fns <- Filter(function(f) is.function(get(f, envir = ns)), ls(ns, all.names = TRUE))
  text <- unlist(lapply(fns, function(f) deparse(get(f, envir = ns))))
  expect_true(any(grepl("get_ncf_limits", text, fixed = TRUE)))
  expect_false(any(grepl("MBESS", text, fixed = TRUE)))
})

test_that("the d, R-squared and partial eta-squared intervals are numbers", {
  r2 <- apa.reg.table(lm(mpg ~ wt, data = mtcars))$table_body
  fit <- r2[, "Fit"]
  expect_false(any(grepl("NA", unlist(r2))))
  expect_true(any(fit == "95% CI [.56, .83]"))
  expect_true(any(r2[, "sr2_95%_CI"] == "[.56, .83]"))

  # Smithson (2001): F(1, 42) = 6, 90% interval [.0117, .2801].
  eta <- get.ci.partial.eta.squared(F.value = 6, df1 = 1, df2 = 42, conf.level = .90)
  expect_equal(round(c(eta$LL, eta$UL), 4), c(.0117, .2801))

  d <- apa.d.table(iv = dose, dv = libido, data = viagra)$table_body
  expect_true(any(d == "[-0.55, 2.04]"))
  expect_false(any(grepl("NA", d)))
})
