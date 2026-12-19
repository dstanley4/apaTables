utils::globalVariables(c("difference", "predictor","SE","p", "DFd","DFn","Effect","GGe","HFe","SSd","SSn","ges","r","beta_CI","beta","Epsilon","F"))

#' @description A common task faced by researchers is the creation of APA style (i.e., \emph{American Psychological Association} style) tables from statistical output. In R a large number of function calls are often needed to obtain all of the desired information for a single APA style table, and manually re-creating that table in a word processor is prone to transcription errors. This package builds complete APA style tables directly from analysis output. A single command saves a finished table as a Microsoft Word (.docx) file, ready for a manuscript. Tables can also be placed in Quarto documents (via the bundled apaquarto extension), so a rendered Word or PDF manuscript comes out with the tables already in place -- numbered, titled, and with notes. The same tables can be shown on reveal.js slides, and HTML output is also supported. Using this package minimizes transcription errors and reduces the number of commands needed by the user.
#'
#'  Bugs and feature requests can be reported at: \url{https://github.com/dstanley4/apaTables/issues}
#'
#'  Tutorial at: \url{https://dstanley4.github.io/apaTables/articles/apaTables.html}
#'
#'    Currently, the following tables can be created:
#' \itemize{
#'   \item Correlation tables - Correlation tables (with confidence intervals and descriptive statistics) are created from data frames using \code{\link{apa.cor.table}}.
#'   \item Single "block" regression tables - Single "block" regression tables are created from a regression object using \code{\link{apa.reg.table}}.
#'   \item Multiple "block" regression tables - Multiple "block" regression tables are created from regression objects using \code{\link{apa.reg.table}}.
#'   \item ANOVA tables - An ANOVA F-table can be created via \code{\link{apa.aov.table}} from a regression object (i.e. lm output or aov output). Cell mean/standard deviation tables for 1- and 2-way designs are created from data frames using \code{\link{apa.1way.table}} and \code{\link{apa.2way.table}}.
#'   \item ANOVA tables from afex package - An ANOVA F-table from afex::aov_ez() output (between, within, or mixed designs) can be created via \code{\link{apa.afex.table}}.
#'   \item Standardized mean difference (i.e., \emph{d}-value) tables (with confidence intervals and descriptive statistics) illustrating all possible paired comparisons using a single independent variable are created from data frames using \code{\link{apa.d.table}}.
#'  }
#'@importFrom "stats" "anova" "cor.test" "median" "na.omit" "pf" "sd" "t.test" "var"
#'@importFrom "utils" "capture.output"
#'@importFrom "stats" "confint"
#'@importFrom "dplyr" "mutate" "select" "as_tibble"
#'@importFrom "broom" "glance" "tidy"
#'@importFrom "stats" "qnorm" "rnorm" "lm"
"_PACKAGE"


strip.leading.zero <- function(string.in) {
     string.out = string.in
     id.r.is.one <- string.in == "1.00"
     id.r.is.mone <- string.in == "-1.00"
     string.out <- sub(pattern="0.",replacement=".",x=string.in, fixed=TRUE)
     string.out[id.r.is.one] <- "1.00"
     string.out[id.r.is.mone] <- "-1.00"
     return(string.out)
}

# Formats numbers to a fixed number of decimals, rounding a value exactly
# halfway away from zero, as a reader does by hand: 60.625 prints as 60.63.
# sprintf() rounds the value stored in binary: a half that binary holds
# exactly (60.625) went to the even digit, and any other half (3.055, or
# 1978.125 after arithmetic that left it at 1978.1249999999991) went
# whichever way the last bits fell. Here a value counts as a half when it is
# within one part in 10^13 of one, and never more than a thousandth of the
# last printed digit away; arithmetic noise is far smaller than that and
# real data are never that close without being a half. Every other value
# prints exactly as sprintf() prints it, and so does every value of 10^11 or
# more in units of the last printed digit (10^9 at two decimals): there,
# multiplying by 10^digits can itself move a value onto a half, so the test
# cannot be trusted.
apa_num <- function(x, digits) {
     fmt <- paste0("%.", digits, "f")
     out <- sprintf(fmt, x)
     scaled <- abs(x) * 10^digits
     window <- pmin(1e-13 * scaled, 1e-3)
     half <- is.finite(scaled) & scaled < 1e11 &
          abs(scaled - floor(scaled) - 0.5) <= window
     out[half] <- sprintf(fmt, sign(x[half]) * (floor(scaled[half]) + 1) / 10^digits)
     out
}


txt.ci<- function(cortest.result,strip_zero=TRUE) {
     ci.interval<-cortest.result$conf.int
     ci.lower<- ci.interval[1]
     ci.upper<- ci.interval[2]

     output <- txt.ci.brackets(ci.lower,ci.upper,strip_zero = strip_zero)
     return(output)
}


txt.r <- function(ctest, show_stars = TRUE) {
     r.value=ctest$estimate
     p.value=ctest$p.value
     r.value.txt <- strip.leading.zero(apa_num(r.value, 2))
     if (show_stars == TRUE) {
             r.value.txt <- add.sig.stars(r.value.txt,p.value)
     }
     string.out=sprintf("%s",r.value.txt)
     return(string.out)
}

txt.r.latex <- function(ctest, show_stars = TRUE) {
     r.value=ctest$estimate
     p.value=ctest$p.value
     r.value.txt <- strip.leading.zero(apa_num(r.value, 2))
     if (show_stars == TRUE) {
          r.value.txt <- add.sig.stars.latex(r.value.txt,p.value)
     }
     string.out=sprintf("%s",r.value.txt)
     return(string.out)
}


txt.r.p.console <- function(ctest) {
     r.value=ctest$estimate
     p.value=ctest$p.value

     p_is_small <- FALSE
     if (p.value < .001) {
          p_is_small <- TRUE
     }

     p.value.txt <- strip.leading.zero(apa_num(p.value, 3))
     if (p_is_small == TRUE) {
          p.value.txt <- "p < .001"
     } else {
          p.value.txt <- paste0("p = ", p.value.txt)
     }
     return(p.value.txt)
}

txt.r.p.latex <- function(ctest) {
     r.value=ctest$estimate
     p.value=ctest$p.value

     p_is_small <- FALSE
     if (p.value < .001) {
          p_is_small <- TRUE
     }

     p.value.txt <- strip.leading.zero(apa_num(p.value, 3))
     if (p_is_small == TRUE) {
          p.value.txt <- "$p$ < .001"
     } else {
          p.value.txt <- paste0("$p$ = ", p.value.txt)
     }
     return(p.value.txt)}

txt.R2 <- function(R2.value,p.value) {
     R2.value.txt <- strip.leading.zero(apa_num(R2.value, 3))
     R2.value.txt <- add.sig.stars(R2.value.txt,p.value)
     string.out=sprintf("R2 = %s",R2.value.txt)
}

txt.F <- function(Fvalue,df1,df2) {
     string.out=sprintf("F(%1.0f, %1.0f) = %s",df1,df2,apa_num(Fvalue, 2))
     return(string.out)
}


txt.number <- function(number.in) {
     number.out <- apa_num(number.in, 2)
}



add.decimal.tab <- function(string.in) {
     new.string <- paste("{\\tqdec\\tldot\\tx600 ",string.in,"}")
     return(new.string)
}


get.cors <- function(dv.in,pred.in) {
     num.people <- length(dv.in)
     num.pred <- dim(pred.in)[2]
     r.values <-c()
     p.values <-c()
     for (i in 1:num.pred) {
          cur.pred <- pred.in[,i]
          r.out <- stats::cor.test(dv.in,cur.pred)
          r.values[i] <- r.out$estimate
          p.values[i] <- r.out$p.value
     }
     output <- list()
     output$r <- r.values
     output$p <- p.values
     return(output)
}


# Helper functions
#' @export
print.apa_table <- function(x,...) {
     cat("\n\n")
     tbl <- x
     # A suppressed number (table.number = 0/NA/NULL) is stored as NA: no
     # "Table N" line is printed at all. Read by exact name: once the number
     # is removed (x$table_number <- NULL), `$` would partially match
     # table_number_explicit and print "Table 0" or "Table 1".
     num <- .subset2(tbl, "table_number")
     if (!is.null(num) && length(num) == 1L && !is.na(num)) {
          cat(sprintf("Table %1.0f", num),"\n")
          cat("\n")
     }
     cat(tbl$table_title,"\n")
     cat("\n")
     print(tbl$table_body,row.names=FALSE,quote=FALSE)
     cat("\n")
     cat(tbl$table_note,"\n")
     cat("\n")
     invisible(x)
}



# apaTables 2.0.x returned the correlation, d-value, one-way and two-way
# tables with dotted names (table.body, ...); every table now uses
# underscores. Old code that reads a dotted name gets the new element and
# one deprecation warning per R session (per document in a render) for
# each name, instead of a silent NULL.
apa_table_legacy_names <- c(table.number = "table_number",
                            table.title  = "table_title",
                            table.body   = "table_body",
                            table.note   = "table_note")

apa_table_legacy_name <- function(name) {
     if (!is.character(name) || length(name) != 1L || is.na(name) ||
         !name %in% names(apa_table_legacy_names)) return(name)
     modern <- apa_table_legacy_names[[name]]
     apa_warn_once(paste0("legacy-name-", name), sprintf(
          "`$%s` is deprecated in apaTables 4.0; use `$%s` instead.",
          name, modern))
     modern
}

#' @export
#' @keywords internal
`$.apa_table` <- function(x, name) {
     .subset2(x, apa_table_legacy_name(name), exact = FALSE)
}

#' @export
#' @keywords internal
`[[.apa_table` <- function(x, i, ..., exact = TRUE) {
     .subset2(x, apa_table_legacy_name(i), ..., exact = exact)
}

# Writing through a dotted name (`my_table$table.body <- ...`, or
# `names(my_table$table.body) <- ...`, which R turns into a read and then
# a write) changes the underscore element, exactly as writing through the
# underscore name does, instead of adding a stray dotted element that no
# later read sees.
apa_table_set <- function(x, name, value) {
     cls <- oldClass(x)
     x <- unclass(x)
     x[[apa_table_legacy_name(name)]] <- value
     class(x) <- cls
     x
}

#' @export
#' @keywords internal
`$<-.apa_table` <- function(x, name, value) {
     apa_table_set(x, name, value)
}

#' @export
#' @keywords internal
`[[<-.apa_table` <- function(x, i, value) {
     apa_table_set(x, i, value)
}


# The one-sample t interval for a mean, M +/- t(.975, n - 1) * SD / sqrt(n),
# exactly what stats::t.test() reports. Written out rather than taken from
# t.test() because t.test() stops ("data are essentially constant") when a
# group's scores are all the same -- an all-TRUE group for a TRUE/FALSE dv,
# or a ceiling score on a rating scale -- where the formula gives [M, M].
get.ci.mean <- function(x.vector) {
     x <- x.vector[!is.na(x.vector)]
     n <- length(x)
     half <- stats::qt(0.975, df = n - 1) * stats::sd(x) / sqrt(n)
     lower <- mean(x) - half
     upper <- mean(x) + half

     output <- list()
     output$lower.conf.limit <- apa_num(lower, 2)
     output$upper.conf.limit <- apa_num(upper, 2)
     return(output)
}

# TRUE when a fitted model carries an offset, as an offset() term in its
# formula or through lm()'s offset argument. apaTables refuses such models:
# the offset would print as a predictor row with no estimate, and R2 is then
# not the usual proportion of variance explained.
apa_model_has_offset <- function(model) {
     !is.null(attr(stats::terms(model), "offset")) || !is.null(model$offset)
}

# Is the unevaluated argument `sub.name` (iv, dv, ...) the bare name of a
# column of data? FALSE when the argument was not given (the caller says
# which one is missing); otherwise TRUE, or a stop() that names the mistake:
# data$column, a quoted name, or a name data does not have.
is.valid.name <- function(sub.name, data.col.names, fn = "apaTables", arg = "the variable") {
     # an argument left out arrives as the empty symbol, which R reports as
     # missing here
     if (missing(sub.name) || is.null(sub.name)) return(FALSE)
     shown <- paste(deparse(sub.name, width.cutoff = 500L), collapse = " ")
     if (is.character(sub.name)) {
          stop(sprintf("%s() needs %s as the name of a column in data without quotation marks, for example %s = %s rather than %s = %s.",
                       fn, arg, arg, sub.name[1], arg, shown), call. = FALSE)
     }
     if (is.call(sub.name)) {
          example <- if (identical(sub.name[[1]], as.name("$")) && length(sub.name) == 3)
               deparse(sub.name[[3]]) else "column_name"
          stop(sprintf("%s() needs %s as the name of a column in data on its own, for example %s = %s rather than %s = %s.",
                       fn, arg, arg, example, arg, shown), call. = FALSE)
     }
     if (!is.name(sub.name) || !(as.character(sub.name) %in% data.col.names)) {
          stop(sprintf("%s() cannot find a column called %s in data.", fn, shown), call. = FALSE)
     }
     TRUE
}

add.sig.stars <- function(string.in,p.values.in) {
     string.out <- string.in
     L <- length(p.values.in)
     for (i in 1:L) {
          cur.p.value<-p.values.in[i]
          if (!is.na(cur.p.value)) {
               # Two stars below .01, else one below .05: p = .01 exactly
               # is below .05 and takes one star.
               if (cur.p.value < .01) {
                    string.out[i]<-paste(string.in[i],"**",sep="")
               } else if (cur.p.value < .05) {
                    string.out[i]<-paste(string.in[i],"*",sep="")
               }
          }
     }
     return(string.out)
}

add.sig.stars.latex <- function(string.in,p.values.in) {
     string.out <- string.in
     L <- length(p.values.in)
     for (i in 1:L) {
          cur.p.value<-p.values.in[i]
          if (!is.na(cur.p.value)) {
               # Two stars below .01, else one below .05: p = .01 exactly
               # is below .05 and takes one star.
               if (cur.p.value < .01) {
                    string.out[i]<-paste(string.in[i],"$^{**}$",sep="")
               } else if (cur.p.value < .05) {
                    string.out[i]<-paste(string.in[i],"$^{*}$",sep="")
               }
          }
     }
     return(string.out)
}

txt.ci.brackets<- function(LL,UL,strip_zero=TRUE) {
     ci.lower.txt <- apa_num(LL, 2)
     ci.upper.txt <- apa_num(UL, 2)

     if (strip_zero==TRUE) {
          ci.lower.txt <- strip.leading.zero(ci.lower.txt)
          ci.upper.txt <- strip.leading.zero(ci.upper.txt)
     }
     ci.txt <- sprintf("[%s, %s]",ci.lower.txt,ci.upper.txt)
     return(ci.txt)
}

table_without_intercept_row <- function(df) {
     #check if predictor
     predictor_names <- df$predictor
     is_intercept <- FALSE

     if (predictor_names[1]=="(Intercept)") {
          is_intercept <- TRUE
     }

     #make table without intercept
     if (is_intercept==FALSE) {
          df_lower_table <- df
          df_first_row <- NULL
     } else {
          num_table_rows <- dim(df)[1]
          df_lower_table <- df[2:num_table_rows,]
          df_first_row   <- df[1,]
     }

     output<- list()
     output$lower_table  <- df_lower_table
     output$first_row    <- df_first_row
     output$is_intercept <- is_intercept

     return(output)
}

correlations_with_criterion <- function(df) {
     #assumes df is the model data frame from lm output where criterion is the first column

     #remove weights column if present
     column_names      <- colnames(df)
     column_names_good <- column_names!="(weights)"
     column_names      <- column_names[column_names_good]
     df <- df[,column_names]

     output <- data.frame(predictor=character(),r=numeric(),r_pvalue=numeric())

     for (i in 2:length(column_names)) {
          cor_output <- stats::cor.test(df[,1],df[,i])

          predictor      <- colnames(df)[i]
          r              <- cor_output$estimate
          r_pvalue       <- cor_output$p.value

          output_row <- data.frame(predictor,r,r_pvalue,stringsAsFactors = FALSE)
          output     <- rbind(output,output_row)
     }
     return(output)
}



get_empty_row <- function(df) {
     row <- df[1,]
     for (i in 1:length(names(df))) {
          row[,i] <- NA
     }
     return(row)
}

get_blank_row <- function(df) {
     row <- df[1,]
     for (i in 1:length(names(df))) {
          row[,i] <- ""
     }
     return(row)
}

add_row_to_model_summary <- function(df) {
     new_row <- get_blank_row(df)
     df <- rbind(df,new_row)
     return(df)
}


# Coefficients lm() could not estimate (NA: the column is an exact linear
# combination of earlier ones, or an empty cell left it with no data). A
# table row for one would print NA cells.
apa_aliased_terms <- function(model) {
     b <- stats::coef(model)
     names(b)[is.na(b)]
}
