# read_huxtable.R: huxtable tables, read from the HTML that huxtable writes.
#
# Its HTML has no decimal alignment and no page, so those come from the object.

#' @export
.to_tabular.huxtable <- function(x, call) {
  .need("huxtable", "6.0.2", call)
  doc <- .parse_html(huxtable::to_html(x))
  doc <- .fold_blocks(.inline_classes(doc))
  table <- xml2::xml_find_first(doc, "//table")
  args <- .read_html_table(table)

  # huxtable puts spaces after a number to line it up. They go, and each look
  # of such a cell gets a twin that says it is aligned on its mark. A name with
  # a digit, "Mazda RX4", has no mark to line up.
  n <- NROW(args$body$text)
  at <- which(utils::tail(unname(huxtable::align(x)) == ".", n))
  words <- character(length(at))
  for (k in seq_along(at)) {
    cell <- args$body$text[[at[[k]]]]
    pieces <- if (is.list(cell)) cell else list(list(text = cell))
    last <- length(pieces)
    if (is.character(pieces[[last]]$text)) {
      pieces[[last]]$text <- sub("\u00a0+$", "", pieces[[last]]$text)
    }
    words[[k]] <- paste(lapply(pieces, `[[`, "text"), collapse = "")
    args$body$text[[at[[k]]]] <- if (is.list(cell)) {
      pieces
    } else {
      pieces[[1L]]$text
    }
  }
  at <- at[grepl("^[^[:alpha:]]*[0-9]", words)]
  if (length(at) > 0L) {
    old <- args$body$style[at]
    twins <- args$styles[unique(old), , drop = FALSE]
    twins$decimal <- TRUE
    args$styles$decimal <- NA
    args$body$style[at] <- nrow(args$styles) + match(old, unique(old))
    args$styles <- rbind(args$styles, twins)
  }

  .side(huxtable::position(x))
  .finish(args, table, .hux_width(x))
}

# The table width as CSS. huxtable's own RTF and Word files give a table with
# column widths but no width of its own half of the page.
.hux_width <- function(x) {
  width <- huxtable::width(x)
  if (is.na(width)) {
    if (all(is.na(huxtable::col_width(x)))) "auto" else "50%"
  } else if (is.numeric(width)) {
    paste0(width * 100, "%")
  } else {
    width
  }
}

.side <- function(side) {
  if (side %in% c("left", "right", "wrapleft", "wrapright")) {
    side <- sub("wrap", "", side)
    .lose(
      "approximated",
      paste0("a table on the ", side, " of the page, saved in the middle")
    )
  }
}
