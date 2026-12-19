library(apaTables)

test_that("apa.1way.table returns correct class and type", {
     t1 <- apa.1way.table(iv = dose, dv = libido, data = viagra, table.number = 1)
     expect_s3_class(t1, "apa_table")
     expect_equal(t1$table.type, "oneway")
})

test_that("apa.1way.table has correct table.body structure", {
     t1 <- apa.1way.table(iv = dose, dv = libido, data = viagra)
     expect_true(is.data.frame(t1$table_body))
     expect_equal(nrow(t1$table_body), 3) # Placebo, Low Dose, High Dose
     expect_true("M" %in% names(t1$table_body))
     expect_true("SD" %in% names(t1$table_body))
})

test_that("apa.1way.table returns correct descriptive values", {
     t1 <- apa.1way.table(iv = dose, dv = libido, data = viagra)
     # Placebo group: M = 2.20, SD = 1.30
     expect_equal(t1$table_body$M[1], "2.20")
     expect_equal(t1$table_body$SD[1], "1.30")
     # High Dose group: M = 5.00
     expect_equal(t1$table_body$M[3], "5.00")
})

test_that("apa.1way.table show.conf.interval adds CI column", {
     t1_no_ci <- apa.1way.table(iv = dose, dv = libido, data = viagra)
     t1_ci <- apa.1way.table(iv = dose, dv = libido, data = viagra, show.conf.interval = TRUE)
     expect_false("M_95%_CI" %in% names(t1_no_ci$table_body))
     expect_true("M_95%_CI" %in% names(t1_ci$table_body))
     expect_equal(ncol(t1_ci$table_body), ncol(t1_no_ci$table_body) + 1)
})

test_that("apa.1way.table table.number parameter works", {
     t1 <- apa.1way.table(iv = dose, dv = libido, data = viagra, table.number = 7)
     expect_equal(t1$table_number, 7)
})

test_that("apa.1way.table title mentions DV and IV names", {
     t1 <- apa.1way.table(iv = dose, dv = libido, data = viagra)
     expect_true(grepl("Libido", t1$table_title))
     expect_true(grepl("Dose", t1$table_title))
})

test_that("apa.1way.table has LaTeX components", {
     t1 <- apa.1way.table(iv = dose, dv = libido, data = viagra)
     expect_false(is.null(t1$latex.table.title))
     expect_false(is.null(t1$latex.table.note))
})

test_that("a group whose scores are all the same prints, with a [M, M] interval", {
  df <- data.frame(g = rep(c("ctrl", "treat"), each = 6),
                   y = c(3, 4, 5, 4, 3, 5, 7, 7, 7, 7, 7, 7))
  plain <- apa.1way.table(iv = g, dv = y, data = df)
  expect_identical(plain$table_body$SD, c("0.89", "0.00"))
  ci <- apa.1way.table(iv = g, dv = y, data = df, show.conf.interval = TRUE)
  expect_identical(ci$table_body[["M_95%_CI"]][2], "[7.00, 7.00]")
  # the other group's interval is t.test()'s
  t1 <- stats::t.test(df$y[df$g == "ctrl"])$conf.int
  expect_identical(ci$table_body[["M_95%_CI"]][1],
                   sprintf("[%.2f, %.2f]", t1[1], t1[2]))
  # a TRUE/FALSE dv with an all-TRUE group (proportion 1)
  dl <- data.frame(g = rep(c("ctrl", "treat"), each = 6),
                   passed = c(TRUE, FALSE, TRUE, FALSE, TRUE, TRUE, rep(TRUE, 6)))
  pr <- apa.1way.table(iv = g, dv = passed, data = dl, show.conf.interval = TRUE)
  expect_identical(pr$table_body$M, c("0.67", "1.00"))
  expect_identical(pr$table_body[["M_95%_CI"]][2], "[1.00, 1.00]")
})

test_that("the mean interval equals t.test()'s, missing values left out", {
  set.seed(11)
  for (i in 1:50) {
    x <- stats::rnorm(sample(3:40, 1), 50, 10)
    x[sample(length(x), 1)] <- NA
    ci <- apaTables:::get.ci.mean(x)
    t <- stats::t.test(x)$conf.int
    expect_equal(as.numeric(c(ci$lower.conf.limit, ci$upper.conf.limit)),
                 as.numeric(round(t, 2)), tolerance = 1e-9)
  }
})

test_that("data$column and quoted names get one plain message", {
  g <- goggles
  expect_error(
    withCallingHandlers(apa.1way.table(iv = g$alcohol, dv = g$attractiveness, data = g),
                        warning = function(w) stop("leaked warning: ", conditionMessage(w))),
    "for example iv = alcohol rather than iv = g$alcohol", fixed = TRUE)
  expect_error(apa.1way.table(iv = "alcohol", dv = attractiveness, data = g),
               "without quotation marks, for example iv = alcohol", fixed = TRUE)
  expect_error(apa.1way.table(iv = alcohl, dv = attractiveness, data = g),
               "cannot find a column called alcohl in data", fixed = TRUE)
  expect_error(apa.1way.table(iv = alcohol, data = g),
               "A valid dependent variable (dv) must be specified", fixed = TRUE)
  expect_error(apa.2way.table(iv1 = gender, iv2 = g$alcohol, dv = attractiveness, data = g),
               "iv2 = alcohol rather than iv2 = g$alcohol", fixed = TRUE)
  expect_error(apa.d.table(iv = gender, dv = "attractiveness", data = g),
               "dv = attractiveness rather than dv = \"attractiveness\"", fixed = TRUE)
})
