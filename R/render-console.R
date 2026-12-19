#' Print an apa_table_spec to the console
#'
#' Renders a render-agnostic table spec as plain text: "Table N" (when a number
#' is set), the flattened title, the spanners above the column labels, a
#' fixed-width body (multi-line cells stacked on continuation rows) with each
#' row group's label before its rows, then the notes, the first prefixed with
#' "Note. ".
#'
#' @param x an `apa_table_spec` object.
#' @param ... unused; present for S3 method consistency.
#' @return `x` invisibly.
#' @keywords internal
#' @examples
#' spec <- apa.cor.table(data = attitude)$spec
#' print(spec)
#' @export
print.apa_table_spec <- function(x, ...) {
  cat("\n")
  if (!is.na(x$number)) cat(sprintf("Table %d\n\n", x$number))
  if (!is.null(x$title)) cat(as_plaintext(x$title), "\n\n", sep = "")

  labels <- vapply(x$col_labels, as_plaintext, character(1))
  # flatten each cell; multi-line cells keep their embedded "\n"
  cells <- lapply(x$body, function(row) vapply(row, as_plaintext, character(1)))
  mat <- do.call(rbind, c(list(labels), cells))
  # column widths from the widest single line in any cell
  width_of <- function(s) {
    parts <- strsplit(s, "\n", fixed = TRUE)[[1]]
    if (!length(parts)) return(0L)  # blank cell (e.g. correlation lower triangle)
    max(nchar(parts))
  }
  widths <- apply(mat, 2, function(col) max(vapply(col, width_of, integer(1))))

  pad <- function(s, w, align) {
    formatC(s, width = w, flag = if (align == "l") "-" else "")
  }
  print_row <- function(vals) {
    # expand multi-line cells into stacked physical rows
    split_vals <- lapply(vals, function(v) strsplit(v, "\n", fixed = TRUE)[[1]])
    n_lines <- max(vapply(split_vals, length, integer(1)))
    for (li in seq_len(n_lines)) {
      pieces <- vapply(seq_along(split_vals), function(j) {
        s <- if (li <= length(split_vals[[j]])) split_vals[[j]][li] else ""
        pad(s, widths[j], x$col_align[j])
      }, character(1))
      cat(paste(pieces, collapse = "  "), "\n", sep = "")
    }
  }
  # spanners, highest level first, each label centred over its columns
  starts <- cumsum(c(0L, widths + 2L))[seq_along(widths)]
  sp_level <- function(sp) if (is.null(sp$level)) 1L else as.integer(sp$level)
  levs <- sort(unique(vapply(x$spanners, sp_level, integer(1))), decreasing = TRUE)
  for (lev in levs) {
    line <- strrep(" ", sum(widths) + 2L * (length(widths) - 1L))
    for (sp in Filter(function(s) sp_level(s) == lev, x$spanners)) {
      lab <- as_plaintext(sp$label)
      from <- starts[min(sp$cols)]
      span <- starts[max(sp$cols)] + widths[max(sp$cols)] - from
      at <- from + max(0L, (span - nchar(lab)) %/% 2L)
      substr(line, at + 1L, at + nchar(lab)) <- lab
    }
    cat(sub(" +$", "", line), "\n", sep = "")
  }
  print_row(labels)
  # a row group's label goes before its first row
  group_at <- list()
  for (rg in x$row_groups) group_at[[as.character(min(rg$rows))]] <- as_plaintext(rg$label)
  for (r in seq_along(cells)) {
    g <- group_at[[as.character(r)]]
    if (!is.null(g)) cat(g, "\n", sep = "")
    print_row(cells[[r]])
  }
  cat("\n")
  for (k in seq_along(x$notes)) {
    cat(if (k == 1L) "Note. " else "", as_plaintext(x$notes[[k]]), "\n", sep = "")
  }
  invisible(x)
}
