# read_flextable.R: flextable tables, read from the HTML that flextable writes.
#
# The HTML leaves out Word fields and equations, and cannot say which rows stay
# together, so those come from the object. flextable is GPL-3: nothing here is
# taken from its source.

#' @export
.to_tabular.flextable <- function(x, call) {
  .need("flextable", "0.10.5", call)
  .flex_losses(x)
  x <- .flex_equations(x)
  html <- as.character(flextable::htmltools_value(x, ft.shadow = FALSE))
  doc <- .fold_blocks(.inline_classes(.parse_html(html)))
  table <- xml2::xml_find_first(doc, "//table")
  .flex_footer(table)
  args <- .read_html_table(table)

  layout <- x$properties
  if (layout$layout == "fixed") {
    args$width <- unname(dim(x)$widths)
  }
  # TRUE anywhere in a row keeps the row with the next one.
  stay <- x$body$styles$pars$keep_with_next$data
  if (any(stay)) {
    n <- NROW(args$body$text)
    args$keep <- c(rowSums(stay) > 0, rep(FALSE, n))[seq_len(n)]
  }
  .side(layout$align)
  spec <- do.call(tabular::new_tabular, args)
  if (layout$layout == "autofit" && isTRUE(layout$width > 0)) {
    spec <- tabular::preset(spec, width_mode = "window")
  }
  spec
}

# A footer row with several cells, such as a row of totals, is part of the
# table; only lines over the full width are notes. Rows above it go with it.
.flex_footer <- function(table) {
  rows <- xml2::xml_find_all(table, "./tfoot/tr")
  many <- which(xml2::xml_find_num(rows, "count(./td | ./th)") > 1)
  if (length(many) == 0L) {
    return()
  }
  body <- xml2::xml_find_first(table, "./tbody")
  for (row in as.list(rows[seq_len(max(many))])) {
    xml2::xml_add_child(body, row)
    xml2::xml_remove(row)
  }
}

.flex_losses <- function(x) {
  for (part in x[c("header", "body", "footer")]) {
    for (piece in part$content$data) {
      if (any(!is.na(piece$word_field_data))) {
        .lose("dropped", "a Word field, such as an automatic page number")
      }
      if (any(!is.na(piece$eq_data))) {
        .lose("approximated", "an equation, saved as its source text")
      }
    }
  }
}

# Without the equatags package flextable writes "NA" for an equation.
.flex_equations <- function(x) {
  for (part in c("header", "body", "footer")) {
    data <- x[[part]]$content$data
    for (k in seq_along(data)) {
      at <- which(!is.na(data[[k]]$eq_data))
      if (length(at) > 0L) {
        data[[k]]$txt[at] <- data[[k]]$eq_data[at]
        data[[k]]$eq_data[at] <- NA_character_
      }
    }
    x[[part]]$content$data <- data
  }
  x
}
