# read_gt.R: gt tables, read from the HTML that gt itself writes.
#
# gt works out all its options, stripes and custom CSS in that HTML, so the
# reader needs only the page options and the table width from the object.

#' @export
.to_tabular.gt_group <- function(x, call) {
  .need("gt", "1.4.0", call)
  lapply(seq_len(nrow(x$gt_tbls)), \(k) .to_tabular(gt::grp_pull(x, k), call))
}

#' @export
.to_tabular.gt_tbl <- function(x, call) {
  .need("gt", "1.4.0", call)
  option <- .gt_options(x)
  if (isTRUE(option("ihtml_active"))) {
    .lose("dropped", "the interactive features of `opt_interactive()`")
    x <- gt::tab_options(x, ihtml.active = FALSE)
  }
  html <- as.character(gt::as_raw_html(x, inline_css = TRUE))
  table <- xml2::xml_find_first(.parse_html(html), "//table")
  has <- function(class) {
    \(rows) {
      grepl(paste0("(^| )", class, "( |$)"), xml2::xml_attr(rows, "class"))
    }
  }
  args <- .read_html_table(
    table,
    has("gt_heading"),
    has("gt_group_heading_row")
  )

  page <- .gt_page(option)
  inside <- diff(c(page$left, page$width - page$right))
  args$width <- .gt_widths(table, option("table_width"), inside)
  args$page <- page$settings
  spec <- do.call(tabular::new_tabular, args)
  if (identical(option("table_width"), "100%")) {
    spec <- tabular::preset(spec, width_mode = "window")
  }
  spec
}

# A function that looks up one option.
.gt_options <- function(x) {
  options <- x[["_options"]]
  \(name) options$value[[match(name, options$parameter)]]
}

# Column widths in inches; NULL when gt leaves them to the text.
.gt_widths <- function(table, table_width, inside) {
  col <- xml2::xml_attr(xml2::xml_find_all(table, "./colgroup/col"), "style")
  width <- vapply(
    col,
    \(s) {
      css <- .css_parse(s)
      if ("width" %in% names(css)) css[["width"]] else NA_character_
    },
    "",
    USE.NAMES = FALSE
  )
  if (all(is.na(width))) {
    return(NULL)
  }
  whole <- .css_length(table_width, inside * 72)
  if (is.na(whole)) {
    whole <- inside * 72
  }
  vapply(
    width,
    \(w) if (is.na(w)) NA_real_ else .css_length(w, whole) / 72,
    0,
    USE.NAMES = FALSE
  )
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
