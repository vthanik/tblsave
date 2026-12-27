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
  # The print form indents with spaces; the levels are only in the row frame.
  form <- formatters::matrix_form(x, expand_newlines = FALSE)
  rows <- formatters::make_row_df(x)
  pages <- .row_pages(x)
  # The label of a page is one of its titles. Its row stays only when it holds
  # a note or is all there is of the group.
  page <- ifelse(pages$label & rows$nrowrefs == 0L, NA, pages$page)
  page <- match(page, unique(page[!is.na(page)]))
  if (length(page) == 0L || !any(pages$paged)) {
    return(.read_print_form(form, rows))
  }
  lapply(seq_len(max(page, na.rm = TRUE)), \(k) {
    at <- which(page == k)
    .read_print_form(
      .page_form(form, at, pages$titles[[at[[1L]]]]),
      .page_rows(rows, at)
    )
  })
}

# The page of each printed row, its page titles, and whether it is the label of
# a page. `formatters::do_forced_paginate()` does this too, but it loses summary
# rows, empty groups and what follows a split with pages (rtables 0.6.17).
.row_pages <- function(x) {
  page <- integer()
  titles <- list()
  is_label <- logical()
  last <- 0L
  walk <- function(node, titles_in, own, starts = FALSE) {
    add <- function(n, label = FALSE) {
      page <<- c(page, rep(own, n))
      titles <<- c(titles, rep(list(titles_in), n))
      is_label <<- c(is_label, rep(label, n))
    }
    if (inherits(node, "TableRow")) {
      return(add(1L))
    }
    if (node@labelrow@visible) {
      add(1L, label = starts && nrow(node) > 1L)
    }
    if (inherits(node, "TableTree")) {
      add(nrow(rtables::content_table(node)))
    }
    # Only a split has this slot, and it is NA for a split without pages.
    prefix <- if (inherits(node, "TableTree")) node@page_title_prefix else NA
    for (child in rtables::tree_children(node)) {
      if (is.na(prefix)) {
        walk(child, titles_in, own)
      } else {
        last <<- last + 1L
        title <- paste0(prefix, ": ", formatters::obj_label(child))
        walk(child, c(titles_in, title), last, starts = TRUE)
      }
    }
  }
  walk(x, formatters::page_titles(x), 0L)
  # Rows of one parent before and after a page of its own are two pages.
  run <- rle(page)
  list(
    page = rep(seq_along(run$lengths), run$lengths),
    titles = titles,
    label = is_label,
    paged = page > 0L
  )
}

# The print form with only the header and the body rows `at`.
.page_form <- function(form, at, titles) {
  head <- attr(form, "nrow_header")
  keep <- c(seq_len(head), head + at)
  for (part in c("strings", "spans", "aligns", "display")) {
    form[[part]] <- form[[part]][keep, , drop = FALSE]
  }
  # A note on the header is on every page.
  noted <- form$ref_fnote_df
  if (NROW(noted) > 0L) {
    here <- is.na(noted$row) | noted$row < 1L | noted$row %in% at
    printed <- paste0("{", noted$symbol, "} - ", noted$msg)
    form$ref_footnotes <- unique(printed[here])
  }
  form$page_titles <- titles
  form
}

.page_rows <- function(rows, at) {
  rows <- rows[at, , drop = FALSE]
  rows$indent <- rows$indent - min(rows$indent)
  rows
}

# Numbers first, then symbols, as `toString()` prints them.
.sort_notes <- function(notes) {
  mark <- sub("^\\{(.*?)\\}.*$", "\\1", notes, perl = TRUE)
  number <- suppressWarnings(as.numeric(mark))
  notes[order(is.na(number), number, mark)]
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
  before <- apply(shown, 1L, cumsum)
  first <- matrix(before, ncol = nc, byrow = TRUE) + nc * (row(shown) - 1L)
  merge <- ifelse(form$spans > 1L, first, NA)

  # The divider below a row; the one after the last row is not printed.
  divider <- rows$trailing_sep
  if (nr > 0L) {
    divider[[nr]] <- NA
  }
  above <- form$header_section_div
  odd <- setdiff(c(divider, above), c(NA, " ", "-", "\u2014", "_", "="))
  for (mark in odd) {
    .lose(
      "approximated",
      paste0("a divider of `", mark, "`, saved as a line")
    )
  }
  ruler <- setdiff(form$horizontal_sep, c("-", "\u2014", "_", "="))
  for (mark in ruler) {
    .lose(
      "approximated",
      paste0(
        "the lines of `",
        mark,
        "` around the header, saved as solid lines"
      )
    )
  }
  if (!is.na(above) && above != " ") {
    .lose("approximated", "a second line below the header, saved as one line")
  }
  if (form$table_inset > 0L) {
    .lose("dropped", "the inset of the table from the left margin")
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
        align <- c(
          decimal = "center",
          dec_left = "left",
          dec_right = "right"
        )[[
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
    # Blank lines between others stay; a part that is only blank is not there.
    unlist(lapply(list(...), \(part) if (any(nzchar(part))) part))
  }
  titles <- as.character(
    lines(form$main_title, form$subtitles, form$page_titles)
  )
  groups <- list(
    .sort_notes(as.character(form$ref_footnotes)),
    form$main_footer,
    form$prov_footer
  )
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
