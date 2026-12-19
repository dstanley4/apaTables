# In an R Markdown knit (not a Quarto render) a table prints its number,
# title and note as paragraphs, because no apaquarto filter is there to turn
# the empty .apa-table-meta div into a caption and note.

knit_one <- function(code, to, quarto = FALSE) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  rmd <- file.path(dir, "doc.Rmd")
  writeLines(c("```{r, echo = FALSE}", code, "```"), rmd)
  withr::local_envvar(QUARTO_DOCUMENT_PATH = if (quarto) dir else NA,
                      QUARTO_DOCUMENT_FILE = NA, QUARTO_PROJECT_DIR = NA)
  withr::local_options(knitr.in.progress = NULL)
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  knitr::opts_knit$set(rmarkdown.pandoc.to = to)
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old), add = TRUE)
  out <- knitr::knit(rmd, output = file.path(dir, "doc.md"), quiet = TRUE,
                     envir = new.env())
  paste(readLines(out, warn = FALSE), collapse = "\n")
}

test_that("R Markdown HTML: number, title and note as paragraphs", {
  md <- knit_one("apaTables::apa.cor.table(data = attitude[, 1:3], table.number = 4)", "html")
  expect_match(md, "**Table 4**", fixed = TRUE)
  expect_match(md, "*Descriptive Statistics and Correlations*", fixed = TRUE)
  expect_match(md, "*Note*. *N* = number of cases.", fixed = TRUE)
  expect_match(md, "\\* indicates *p* < .05.", fixed = TRUE)
  expect_false(grepl("apa-table-meta", md, fixed = TRUE))
})

test_that("a Quarto render keeps the meta div for apaquarto", {
  md <- knit_one("apaTables::apa.cor.table(data = attitude[, 1:3])", "html", quarto = TRUE)
  expect_match(md, "apa-table-meta", fixed = TRUE)
  expect_false(grepl("**Table 1**", md, fixed = TRUE))
})

test_that("R Markdown: an entry-point call is framed too and not told to change format", {
  expect_no_warning(md <- knit_one(paste(
    "t <- apaTables::apa.d.table(iv = gender, dv = attractiveness, data = apaTables::goggles)",
    "apaTables::apa.quarto.pdf(x = t, title = \"My Own Title\")", sep = "\n"), "html"))
  expect_match(md, "*My Own Title*", fixed = TRUE)
  expect_match(md, "*Note*. *n* indicates group size.", fixed = TRUE)
})

test_that("R Markdown: no number line for an unnumbered table", {
  md <- knit_one("apaTables::apa.cor.table(data = attitude[, 1:3], table.number = NA)", "html")
  expect_false(grepl("**Table", md, fixed = TRUE))
  expect_match(md, "*Descriptive Statistics and Correlations*", fixed = TRUE)
})

test_that("R Markdown PDF: LaTeX title and note, Greek as a macro, packages requested", {
  md <- knit_one(paste("b1 <- lm(sales ~ adverts, data = apaTables::album)",
                       "apaTables::apa.reg.table(b1)", sep = "\n"), "latex")
  expect_match(md, "\\noindent\\textbf{Table 1}", fixed = TRUE)
  expect_match(md, "\\textit{Note}.", fixed = TRUE)
  expect_match(md, "\\setlength\\LTleft{0pt}", fixed = TRUE)
  # beta in the note is a LaTeX macro: pdflatex stops at a literal one
  expect_false(grepl("β", md, fixed = TRUE))
})

test_that("R Markdown Word: the body is a flextable, sized to the page", {
  md <- knit_one(paste("b1 <- lm(sales ~ adverts, data = apaTables::album)",
                       "b2 <- lm(sales ~ adverts + airplay + attract, data = apaTables::album)",
                       "apaTables::apa.reg.table(b1, b2)", sep = "\n"), "docx")
  expect_match(md, "```{=openxml}", fixed = TRUE)
  expect_match(md, "**Table 1**", fixed = TRUE)
  expect_match(md, "*Note*.", fixed = TRUE)
})

test_that("R Markdown numbers tables the way apa.save() does, from 1 in each document", {
  code <- paste(
    "apaTables::apa.cor.table(data = attitude[, 1:3])",
    "```", "", "```{r, echo = FALSE}",
    "apaTables::apa.cor.table(data = attitude[, 1:3])",
    "```", "", "```{r, echo = FALSE}",
    "apaTables::apa.cor.table(data = attitude[, 1:3], table.number = NA)",
    "```", "", "```{r, echo = FALSE}",
    "apaTables::apa.cor.table(data = attitude[, 1:3], table.number = 5)",
    "```", "", "```{r, echo = FALSE}",
    "t <- apaTables::apa.cor.table(data = attitude[, 1:3])",
    "apaTables::apa.quarto.html(x = t)", sep = "\n")
  md <- knit_one(code, "html")
  numbers <- regmatches(md, gregexpr("\\*\\*Table [0-9]+\\*\\*", md))[[1]]
  expect_identical(numbers, c("**Table 1**", "**Table 2**", "**Table 5**", "**Table 6**"))
  # a second document in the same R session starts again at 1
  md2 <- knit_one("apaTables::apa.cor.table(data = attitude[, 1:3])", "html")
  expect_match(md2, "**Table 1**", fixed = TRUE)
})

test_that("a title given as markdown is italic run by run", {
  f <- apaTables:::apa_rmarkdown_italic_md
  expect_identical(f("*M* and *SD* by Condition"), "M *and* SD *by Condition*")
  expect_identical(f(" My Title "), "*My Title*")
  expect_identical(f("Plain Title"), "*Plain Title*")
  expect_identical(f("Means of *M* Scores"), "*Means of* M *Scores*")
  # and pandoc reads them as intended
  skip_if(Sys.which("pandoc") == "", "pandoc not available")
  html <- system2("pandoc", c("-f", "markdown", "-t", "html"),
                  input = f("Means of *M* Scores"), stdout = TRUE)
  expect_match(paste(html, collapse = ""), "<em>Means of</em> M <em>Scores</em>", fixed = TRUE)
})

test_that("R Markdown counts tables across a child document", {
  # forward slashes: a Windows path written into a chunk option is R code,
  # where "C:\\Users" would read as an escape
  dir <- normalizePath(withr::local_tempdir(), winslash = "/")
  writeLines(c("```{r, echo = FALSE}", "apaTables::apa.cor.table(data = attitude[, 1:3])", "```"),
             file.path(dir, "child.Rmd"))
  code <- paste(
    "apaTables::apa.cor.table(data = attitude[, 1:3])", "```", "",
    sprintf("```{r, child = '%s'}", file.path(dir, "child.Rmd")), "```", "",
    "```{r, echo = FALSE}", "apaTables::apa.cor.table(data = attitude[, 1:3])", sep = "\n")
  md <- knit_one(code, "html")
  numbers <- regmatches(md, gregexpr("\\*\\*Table [0-9]+\\*\\*", md))[[1]]
  expect_identical(numbers, c("**Table 1**", "**Table 2**", "**Table 3**"))
})

test_that("R Markdown Word: font.size is applied and the columns measured at that size", {
  w_at <- function(size) {
    ft <- apaTables:::apa_flextable(apa.cor.table(data = attitude[, 1:3]))
    ft <- flextable::autofit(flextable::fontsize(ft, size = size, part = "all"))
    flextable::flextable_dim(ft)$widths
  }
  expect_gt(w_at(14), w_at(12))
  # knitr writes a chunk's warning into the document
  md <- knit_one(paste(
    "t <- apaTables::apa.cor.table(data = attitude[, 1:3])",
    "apaTables::apa.quarto.docx(x = t, font.size = 4)", sep = "\n"), "docx")
  expect_match(md, "below the 6 points", fixed = TRUE)
})

test_that("R Markdown Word: a wide table warns without naming apa.save(); an impossible one does not stop the knit", {
  md <- knit_one(paste("d <- as.data.frame(matrix(stats::rnorm(20 * 50), ncol = 20))",
                       "apaTables::apa.cor.table(data = d)", sep = "\n"), "docx")
  expect_match(md, "Table 1 is too wide for the page at full size", fixed = TRUE)
  expect_no_match(md, "apa.save():", fixed = TRUE)
  md <- knit_one(paste("d <- as.data.frame(matrix(stats::rnorm(40 * 50), ncol = 40))",
                       "apaTables::apa.cor.table(data = d)", sep = "\n"), "docx")
  expect_match(md, "is too wide for a page of this document even in the smallest type, so it is not shown",
               fixed = TRUE)
})
