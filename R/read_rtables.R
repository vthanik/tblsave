# read_rtables.R: rtables and rlistings tables, read from their print form.
#
# Both packages turn a table into the same `MatrixPrintForm` before they print
# it: formatted text, spans, alignment, dividers and notes. These objects hold
# no colours, fonts or lines, so the reader adds a plain look like the one of
# the Word files that rtables.officer writes: Arial 9, bold labels, and lines
# around the header and below the table.

.plain_line <- function(side, width = 0.5) {
  out <- list("solid", width, "#000000")
  names(out) <- paste0("border_", side, c("_style", "_width", "_color"))
  out
}

#' @export
.to_tabular.VTableTree <- function(x, call) {
  .need("rtables", "0.6.17", call)
  pages <- formatters::do_forced_paginate(x)
  if (length(pages) == 0L) {
    # A table of summary rows alone comes back empty.
    pages <- list(x)
  }
  out <- lapply(pages, \(page) {
    # The print form indents with spaces; the levels are only in the row frame.
    .read_print_form(
      formatters::matrix_form(page, expand_newlines = FALSE),
      formatters::make_row_df(page)
    )
  })
  if (length(out) == 1L) out[[1L]] else unname(out)
}

#' @export
.to_tabular.listing_df <- function(x, call) {
  .need("rlistings", "0.2.13", call)
  form <- formatters::matrix_form(x, expand_newlines = FALSE)
  .read_print_form(form, form$row_info)
}

.read_print_form <- function(form, rows) {
  text <- form$strings
  dimnames(text) <- NULL
  nc <- ncol(text)
  head <- seq_len(attr(form, "nrow_header"))
  body <- seq_len(nrow(text))[-head]
  nr <- length(body)

  # Cells that share a span print as one: the first shows, the rest do not.
  shown <- form$display
  first <- t(apply(shown, 1L, cumsum)) + nc * (row(shown) - 1L)
  merge <- ifelse(form$spans > 1L, first, NA)

  # The divider below a row; the one after the last row is not printed.
  divider <- rows$trailing_sep
  if (nr > 0L) {
    divider[[nr]] <- NA
  }
  above <- form$header_section_div
  odd <- setdiff(c(divider, above), c(NA, " ", "-", "\u2014", "_", "="))
  for (mark in odd) {
    .lose("approximated", paste0("a divider of `", mark, "`, saved as a line"))
  }

  styles <- .style_book()
  label <- rows$node_class %in% c("LabelRow", "ContentRow")
  style <- matrix(NA_integer_, nrow(text), nc)
  for (i in seq_len(nrow(text))) {
    k <- i - length(head)
    line <- list(valign = "top")
    if (k <= 0L) {
      line <- list(valign = "bottom", bold = TRUE)
      if (i == 1L) {
        line <- c(line, .plain_line("top"))
      }
      if (i == length(head)) {
        line <- c(line, .plain_line("bottom"))
        if (identical(above, " ")) {
          line$padding_bottom <- 10
        }
      }
    } else if (identical(divider[[k]], " ")) {
      line$padding_bottom <- 10
    } else if (k == nr || !is.na(divider[[k]])) {
      line <- c(line, .plain_line("bottom"))
    }
    for (j in seq_len(nc)) {
      look <- line
      align <- form$aligns[i, j]
      if (align %in% c("decimal", "dec_left", "dec_right")) {
        look$decimal <- TRUE
        align <- c(decimal = "center", dec_left = "left", dec_right = "right")[[
          align
        ]]
      }
      look$align <- align
      if (k > 0L && j == 1L) {
        look$bold <- if (label[[k]]) TRUE
        if (rows$indent[[k]] > 0L) {
          look$padding_left <- 5.4 + 9 * rows$indent[[k]]
        }
      }
      if (k < 0L && form$spans[i, j] > 1L && nzchar(text[i, j])) {
        look <- c(look, .plain_line("bottom"))
      }
      style[i, j] <- styles$id(look)
    }
  }

  lines <- function(...) {
    text <- c(...)
    text[nzchar(text)]
  }
  titles <- lines(form$main_title, form$subtitles, form$page_titles)
  groups <- list(form$ref_footnotes, form$main_footer, form$prov_footer)
  groups <- Filter(length, lapply(groups, lines))
  # A small gap sets the kinds of notes apart.
  opens <- unlist(lapply(groups, \(g) seq_along(g) == 1L))
  notes <- as.character(unlist(groups))
  note_style <- vapply(
    seq_along(notes),
    \(k) {
      styles$id(list(
        align = "left",
        font_size = 8,
        padding_top = if (opens[[k]]) 4
      ))
    },
    1L
  )
  part <- function(i) {
    list(
      text = text[i, , drop = FALSE],
      style = style[i, , drop = FALSE],
      merge = merge[i, , drop = FALSE]
    )
  }
  title_style <- styles$id(list(align = "left", bold = TRUE))
  tabular::new_tabular(
    body = part(body),
    header = part(head),
    titles = list(text = titles, style = rep(title_style, length(titles))),
    footnotes = list(text = notes, style = note_style),
    styles = styles$table(),
    keep = label,
    font_family = "Arial",
    font_size = 9
  )
}
