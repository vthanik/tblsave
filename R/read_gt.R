# read_gt.R: gt tables, read from the HTML that gt itself writes.
#
# gt works out all its options, stripes and custom CSS in that HTML, so the
# reader needs only the page options and the table width from the object.

#' @export
.to_tabular.gt_group <- function(x, call) {
  lapply(seq_len(nrow(x$gt_tbls)), \(k) .to_tabular(gt::grp_pull(x, k), call))
}

#' @export
.to_tabular.gt_tbl <- function(x, call) {
  option <- .gt_options(x)
  if (isTRUE(option("ihtml_active"))) {
    .lose("dropped", "the interactive features of `opt_interactive()`")
    x <- gt::tab_options(x, ihtml.active = FALSE)
  }
  x <- .gt_rows(x)
  html <- as.character(gt::as_raw_html(x, inline_css = TRUE))
  table <- xml2::xml_find_first(.parse_html(html), "//table")
  has <- function(class) {
    \(rows) {
      grepl(paste0("(^| )", class, "( |$)"), xml2::xml_attr(rows, "class"))
    }
  }
  if (!is.na(xml2::xml_find_first(table, "./caption"))) {
    .lose("approximated", "the caption, saved as the first title line")
  }
  args <- .read_html_table(
    table,
    has("gt_heading"),
    has("gt_group_heading_row")
  )

  # A browser gives a group without a label no line of text, only its padding.
  empty <- which(args$body$text[, 1L] %in% "")
  empty <- empty[has("gt_group_heading_row")(
    xml2::xml_find_all(table, "./tbody/tr")
  )[empty]]
  if (length(empty) > 0L) {
    look <- args$body$style[empty, , drop = FALSE]
    twins <- args$styles[unique(look[!is.na(look)]), , drop = FALSE]
    twins$font_size <- 1
    args$body$style[empty, ] <- nrow(args$styles) +
      match(look, unique(look[!is.na(look)]))
    args$styles <- rbind(args$styles, twins)
  }

  # gt writes these lines in its RTF files only.
  before <- x[["_heading"]]$preheader
  if (length(before) > 0L) {
    args$styles[nrow(args$styles) + 1L, "align"] <- "left"
    args$titles$text <- c(as.list(as.character(before)), args$titles$text)
    args$titles$style <- c(
      rep(nrow(args$styles), length(before)),
      args$titles$style
    )
  }

  .gt_place(option)
  page <- .gt_page(option)
  inside <- diff(c(page$left, page$width - page$right))
  args$page <- page$settings
  .finish(args, table, option("table_width"), inside)
}

# `gt::gt_split()` (gt 1.4.0) cuts the data but keeps the row numbers of the
# whole table, so all its tables but the first print NA. Each row goes back to
# its number here, which formats and styles use too.
.gt_rows <- function(x) {
  at <- x[["_stub_df"]]$rownum_i
  data <- x[["_data"]]
  if (length(at) == nrow(data) && any(at > nrow(data))) {
    x[["_data"]] <- data[match(seq_len(max(at)), at), , drop = FALSE]
  }
  x
}

# A function that looks up one option.
.gt_options <- function(x) {
  options <- x[["_options"]]
  \(name) options$value[[match(name, options$parameter)]]
}

# tabular prints every table in the middle of the page.
.gt_place <- function(option) {
  margin <- c(option("table_margin_left"), option("table_margin_right"))
  auto <- margin == "auto"
  if (all(auto)) {
    return(invisible())
  }
  zero <- !auto & vapply(margin, \(m) .css_length(m) %in% 0, NA)
  if (identical(unname(zero), !auto)) {
    # A side without a margin holds the table; both sides hold it at the left.
    .side(if (zero[[1L]]) "left" else "right")
  } else {
    .lose(
      "approximated",
      "the margin beside the table, saved in the middle of the page"
    )
  }
}

# Page options that differ from gt's own defaults; the rest is left to the
# user's session. Lengths are in inches.
.gt_page <- function(option) {
  inch <- function(name) .css_length(option(name)) / 72
  margin <- c(
    inch("page_margin_top"),
    inch("page_margin_right"),
    inch("page_margin_bottom"),
    inch("page_margin_left")
  )
  size <- c(inch("page_width"), inch("page_height"))
  landscape <- option("page_orientation") == "landscape"
  settings <- list()
  if (landscape) {
    settings$orientation <- "landscape"
  }
  if (any(margin != 1)) {
    settings$margins <- margin
  }
  short <- sort(size)
  paper <- list(letter = c(8.5, 11), a4 = c(8.27, 11.69))
  known <- vapply(paper, \(p) all(abs(p - short) < 0.02), NA)
  if (known[["a4"]]) {
    settings$paper_size <- "a4"
  } else if (!any(known)) {
    .lose(
      "approximated",
      paste0(
        "a page of ",
        size[[1L]],
        " x ",
        size[[2L]],
        " inches, saved on standard paper"
      )
    )
  }
  for (band in c("header", "footer")) {
    if (inch(paste0("page_", band, "_height")) != 0.5) {
      .lose("dropped", paste0("the height of the page ", band))
    }
  }
  if (isTRUE(option("page_numbering"))) {
    settings$pagehead <- list(right = "Page {page} of {npages}")
  }
  list(
    settings = settings,
    width = if (landscape) max(size) else min(size),
    left = margin[[4L]],
    right = margin[[2L]]
  )
}
