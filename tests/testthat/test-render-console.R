test_that("console renderer prints number, title, body, note", {
  s <- apa_spec_start(2) |>
    apa_col("Predictor", "l", list("Adverts", "Airplay")) |>
    apa_col(apa_sym("b"), "r", list(richtext(".08"), richtext(".90"))) |>
    apa_note("* p < .05.") |>
    apa_spec_finish(title = "Regression of Sales", number = 2L)

  out <- paste(capture.output(print(s)), collapse = "\n")
  expect_match(out, "Table 2")
  expect_match(out, "Regression of Sales")
  expect_match(out, "Predictor")
  expect_match(out, "Adverts")
  expect_match(out, "Note\\. \\* p < .05\\.")
})

test_that("console renderer handles blank cells (correlation lower triangle)", {
  # a spec with empty cells used to crash width_of: max(integer(0)) -> -Inf (double),
  # which violated vapply(col, width_of, integer(1)).
  s <- apa_spec_start(2) |>
    apa_col("Variable", "l", list("1. x", "2. y")) |>
    apa_col("1", "r", list(richtext(""), richtext(".50"))) |>
    apa_col("2", "r", list(richtext(""), richtext(""))) |>
    apa_spec_finish(title = "Correlations")
  expect_no_error(print(s))

  # and the real builder path that exposed it
  expect_no_error(print(apa.cor.table(attitude)$spec))
})

test_that("console renderer is stable (snapshot)", {
  s <- apa_spec_start(2) |>
    apa_col("Predictor", "l", list("Adverts", "Airplay")) |>
    apa_col(apa_sym("b"), "r", list(richtext(".08"), richtext(".90"))) |>
    apa_note("* p < .05.") |>
    apa_spec_finish(title = "Regression of Sales", number = 2L)
  expect_snapshot(print(s))
})

test_that("the spec prints 'Note.' once, before the first note", {
  out <- capture.output(print(apa.cor.table(data = attitude[, 1:3])$spec))
  expect_identical(sum(grepl("^Note\\. ", out)), 1L)
  expect_true(any(grepl("indicates", out)))
})

test_that("a printed spec shows spanners above the labels and row-group labels", {
  out <- capture.output(print(apa.2way.table(iv1 = gender, iv2 = alcohol,
                                             dv = attractiveness, data = goggles)$spec))
  lab <- grep("^gender", out)
  expect_match(out[lab - 1L], "None.*2 Pints.*4 Pints")
  expect_match(out[lab - 2L], "^ +alcohol$")
  b1 <- lm(sales ~ adverts, data = album)
  b2 <- lm(sales ~ adverts + airplay, data = album)
  out <- capture.output(print(apa.reg.table(b1, b2)$spec))
  m <- grep("^Model [12]$", out)
  expect_length(m, 2L)
  expect_match(out[m[1] + 1L], "^\\(Intercept\\)")
  expect_match(out[m[2] + 1L], "^\\(Intercept\\)")
})

test_that("rt_runs gives one plain run for a string, the runs for a richtext", {
  expect_identical(rt_runs("abc"), list(rt_run("abc")))
  expect_identical(rt_runs(structure("abc", class = "apa_richtext")), list(rt_run("abc")))
  r <- richtext(list(rt_run("M", italic = TRUE), rt_run(" = mean")))
  expect_identical(rt_runs(r), unclass(r))
})
