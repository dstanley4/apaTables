# Code written for apaTables 2.0.x must keep working, or fail loudly, never
# silently. 2.0.x returned the correlation, d-value, one-way and two-way
# tables with dotted names (table.body, ...), named the regression columns
# sr2 / sr2_95%_CI / Difference, and printed sr2 without stars. Each of these
# once gave old code a silent NULL or NA in 4.0 (a correlation table that
# vanished from a rendered deck; a regression extraction that failed several
# chunks later with an error naming tibble()).

# Forget the once-per-session warnings so each test sees its own first one.
forget_legacy_warnings <- function() {
  keys <- ls(apa_version_warned, all.names = TRUE)
  rm(list = keys[startsWith(keys, "legacy-name-")], envir = apa_version_warned)
}

old_names <- c(table.number = "table_number", table.title = "table_title",
               table.body = "table_body", table.note = "table_note")

legacy_tables <- function() {
  list(
    cor  = apa.cor.table(attitude[, 1:3]),
    oneway = apa.1way.table(iv = dose, dv = libido, data = viagra),
    twoway = apa.2way.table(iv1 = gender, iv2 = alcohol, dv = attractiveness, data = goggles),
    d    = apa.d.table(iv = dose, dv = libido, data = viagra)
  )
}

test_that("each dotted name gives the same element as the new name, through $ and [[", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  for (tbl in legacy_tables()) {
    for (old in names(old_names)) {
      new <- old_names[[old]]
      got_dollar <- suppressWarnings(eval(call("$", tbl, as.name(old))))
      got_bracket <- suppressWarnings(tbl[[old]])
      expect_false(is.null(got_dollar))
      expect_identical(got_dollar, tbl[[new]])
      expect_identical(got_bracket, tbl[[new]])
    }
  }
})

test_that("a dotted name warns once, naming the new name, and then stays quiet", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  ct <- apa.cor.table(attitude[, 1:3])
  expect_warning(body <- ct$table.body,
                 "`$table.body` is deprecated in apaTables 4.0; use `$table_body` instead.",
                 fixed = TRUE)
  expect_identical(body, ct$table_body)
  expect_no_warning(ct$table.body)
  expect_no_warning(ct[["table.body"]])
  # each name warns on its own first use
  expect_warning(ct$table.note, "use `$table_note`", fixed = TRUE)
})

test_that("the 2.0.x lecture pattern renders a table, not NULL", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  ct <- apa.cor.table(attitude[, 1:3])
  out <- suppressWarnings(knitr::kable(ct$table.body))
  expect_gt(length(out), 3)
})

test_that("writing through a dotted name changes the underscore element", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  ct <- apa.cor.table(attitude[, 1:3])
  n_before <- length(ct)
  # the 2.0.x idiom: rename a column of the body, then read it back
  # (the correlation body is a matrix, the one-way body a data frame)
  suppressWarnings(colnames(ct$table.body)[1] <- "Var")
  expect_identical(colnames(ct$table_body)[1], "Var")
  expect_identical(colnames(suppressWarnings(ct$table.body))[1], "Var")
  ow <- apa.1way.table(iv = dose, dv = libido, data = viagra)
  suppressWarnings(names(ow$table.body)[1] <- "Dose")
  expect_identical(names(ow$table_body)[1], "Dose")
  suppressWarnings(ct$table.title <- "My title")
  expect_identical(ct$table_title, "My title")
  suppressWarnings(ct[["table.note"]] <- "My note")
  expect_identical(ct$table_note, "My note")
  # no stray dotted element, same length, same class
  expect_false(any(names(old_names) %in% names(ct)))
  expect_identical(length(ct), n_before)
  expect_s3_class(ct, "apa_table")
  # the edited title prints
  expect_output(print(ct), "My title", fixed = TRUE)
  # ordinary assignments and removal behave as on a list
  ct$extra <- 1
  expect_identical(ct$extra, 1)
  ct$extra <- NULL
  expect_identical(length(ct), n_before)
})

test_that("removing the number through either name prints no number", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  for (nm in c("table.number", "table_number")) {
    for (explicit in c(FALSE, TRUE)) {
      ct <- if (explicit) apa.cor.table(attitude[, 1:3], table.number = 5)
            else apa.cor.table(attitude[, 1:3])
      suppressWarnings(ct[[nm]] <- NULL)
      out <- capture.output(print(ct))
      expect_false(any(grepl("^Table [0-9]", out)), label = paste(nm, explicit))
      expect_true(any(grepl("Descriptive Statistics and Correlations", out, fixed = TRUE)))
    }
  }
  # and apa.save() numbers it by position, not by the explicit flag
  ct <- apa.cor.table(attitude[, 1:3]); ct$table_number <- NULL
  expect_identical(apaTables:::apa_document_numbers(list(ct, ct)), c(1L, 2L))
})

test_that("new names, partial matching and unknown names behave as on a plain list", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  ct <- apa.cor.table(attitude[, 1:3])
  plain <- unclass(ct)
  expect_no_warning(ct$table_body)
  expect_identical(ct$table_body, plain$table_body)
  expect_identical(ct$table_b, plain$table_b)        # partial matching kept
  expect_null(ct$no_such_element)
  expect_null(ct[["table_b"]])                        # [[ is exact, as for lists
  expect_identical(ct[["table_b", exact = FALSE]], plain[["table_b", exact = FALSE]])
  expect_identical(ct[[3]], plain[[3]])               # numeric index
  # the aliases add nothing to the object
  expect_false(any(names(old_names) %in% names(ct)))
})

test_that("regression and ANOVA tables accept the dotted names too", {
  forget_legacy_warnings()
  withr::defer(forget_legacy_warnings())
  rt <- apa.reg.table(lm(sales ~ adverts + airplay, data = album))
  at <- apa.aov.table(lm(libido ~ dose, data = viagra))
  expect_identical(suppressWarnings(rt$table.body), rt$table_body)
  expect_identical(suppressWarnings(at$table.title), at$table_title)
})

test_that("apa.reg.table exposes sr2 for existing user code as one finite number", {
  rt <- apa.reg.table(lm(mpg ~ wt + hp, data = mtcars))
  expect_true(all(c("sr2", "sr2_95%_CI") %in% names(rt$table_body)))
  v <- as.numeric(rt$table_body$sr2[2])
  expect_length(v, 1)
  expect_true(is.finite(v))
  # no stars anywhere in the sr2 column, in either block form
  rb <- apa.reg.table(lm(sales ~ adverts, data = album),
                      lm(sales ~ adverts + airplay + attract, data = album))
  expect_false(any(grepl("*", rb$table_body$sr2, fixed = TRUE)))
  expect_false(any(grepl("*", rt$table_body$sr2, fixed = TRUE)))
})

test_that("a block table keeps Difference and the 2.0.x search idiom finds rows", {
  rb <- apa.reg.table(lm(sales ~ adverts, data = album),
                      lm(sales ~ adverts + airplay + attract, data = album))
  b <- rb$table_body
  expect_true("Difference" %in% names(b))
  fit <- b$Difference
  expect_identical(fit[max(which(grepl("95% CI", fit)))], "95% CI [.24, .42]")
  expect_identical(fit[max(which(grepl("Delta R2", fit)))], "Delta R2 = .330**")
  expect_identical(b$sr2[max(which(b$Predictor == "airplay"))], ".25")
  expect_identical(b$sr2[max(which(b$Predictor == "adverts"))], ".26")
  # the "Model" label rows stay
  expect_identical(b$Predictor[c(1, 7)], c("Model 1", "Model 2"))
})

test_that("the note defines sr2 and says the star on b also covers beta and sr2", {
  rt <- apa.reg.table(lm(sales ~ adverts + airplay, data = album))
  expect_match(rt$table_note,
               "sr2 = semipartial correlation squared (the unique R2 for that predictor).",
               fixed = TRUE)
  expect_match(rt$table_note,
               "A significant b indicates that beta and sr2 are also significant.",
               fixed = TRUE)
  note <- as_plaintext(rt$spec$notes[[1]])
  expect_match(note, "sr2 = semipartial correlation squared (the unique R2 for that predictor).",
               fixed = TRUE)
  expect_match(note, "A significant b indicates that \u03b2 and sr2 are also significant.",
               fixed = TRUE)
  # a table with no beta column says only what applies
  d <- album
  d$genre <- factor(rep(c("a", "b"), length.out = nrow(d)))
  nb <- apa.reg.table(lm(sales ~ adverts + genre, data = d))
  expect_false("beta" %in% names(nb$table_body))
  expect_match(nb$table_note, "A significant b indicates that sr2 is also significant.",
               fixed = TRUE)
  expect_match(as_plaintext(nb$spec$notes[[1]]),
               "A significant b indicates that sr2 is also significant.", fixed = TRUE)
})
