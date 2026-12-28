# ---
# repo: vthanik/tblsave
# file: standalone-table-to-df.R
# last-updated: 2026-12-28
# license: https://unlicense.org
# imports: [gt, xml2]
# ---
#
# One file, one function: `table_to_df()` turns a finished table into a plain
# data frame. Copy the file into a project and `source()` it, or run
# `usethis::use_standalone("vthanik/tblsave", "table-to-df")` in a package.
#
#   df <- table_to_df(x)          # gt, gtsummary, rtables, rlistings
#   df <- table_to_df(x, data)    # a tfrmt, with the data it formats
#   dfs <- table_to_df(x)         # a gt_group or a list: a list of data frames
#
# The data frame has one row per printed row and one text column per printed
# column, named as in the data. The printed header is the "label" attribute of
# each column. Four columns come first:
#
#   .row_type  body, summary or grand_summary; rtables: body, label or content
#   .group     the group heading above the row, in a gt table with row groups
#   .parent    the label of the nearest row above with a smaller indent, such as
#              the system organ class of a preferred term
#   .indent    the indent level of the row label: 0, 1, 2, ...
#
# All the rest is in attributes, each a data frame:
#
#   titles     type, text
#   columns    column, label, big_n, spanner_1 (nearest the label), spanner_2, ...
#   footnotes  type, mark, text, and the part, row and column that hold the mark
#   cells      every printed cell: where it is, its text, its HTML and its style
#   options    the options of a gt table: parameter, value
#   source     the data behind a gt table, unformatted, with its hidden columns
#
# In `cells`, `row` counts the rows of the data frame for the parts "body" and
# "group" (a group heading has the number of the first row under it), and lines
# from the top for the other parts. A table without data has the part "no_data",
# the message gt prints instead of rows. Styles are as gt draws them in HTML, with
# options, themes and `tab_style()` already combined. `mixed` marks a cell with
# pieces that look different, such as one bold word: `html` shows which.
#
# A superscript is written with a caret, so 10 to the power -5 is "10^-5".
#
# rtables and rlistings objects hold no colours or fonts, so for these the
# style is the alignment and the indent only.
#
# `df[rows, ]` in base R drops the attributes, so read them first.
#
# ## Changelog
#
# 2026-12-27:
# * First version.
#
# nocov start

table_to_df <- function(x, ...) {
  if (inherits(x, "tfrmt")) {
    x <- tfrmt::print_to_gt(x, ...)
  }
  if (inherits(x, "gtsummary")) {
    x <- gtsummary::as_gt(x)
  }
  if (inherits(x, "gt_group")) {
    x <- lapply(seq_len(nrow(x$gt_tbls)), function(k) gt::grp_pull(x, k))
  }
  if (inherits(x, "gt_tbl")) {
    return(.ttd_gt(x))
  }
  if (inherits(x, c("VTableTree", "listing_df"))) {
    return(.ttd_rtables(x))
  }
  if (is.list(x) && !is.data.frame(x) && all(class(x) %in% .ttd_lists)) {
    return(lapply(x, table_to_df, ...))
  }
  stop(
    "`x` must be a gt, gtsummary, tfrmt, rtables or rlistings table, ",
    "or a list of them, not an object of class ",
    paste(class(x), collapse = "/"),
    ".",
    call. = FALSE
  )
}

.ttd_lists <- c("list", "tbl_split")

# gt ------------------------------------------------------------------------

.ttd_gt <- function(x) {
  options <- x[["_options"]]
  source <- as.data.frame(x[["_data"]])
  option <- function(name) options$value[[match(name, options$parameter)]]

  # Show what a reader of the data frame must not miss, one note per line, and
  # give a mark the same form in the table and in the note.
  x <- gt::tab_options(
    x,
    ihtml.active = FALSE,
    column_labels.hidden = FALSE,
    footnotes.multiline = TRUE,
    footnotes.spec_ref = "^i",
    footnotes.spec_ftr = "^i",
    source_notes.multiline = TRUE
  )
  # `gt::gt_split()` cuts the data but keeps the row numbers of the whole table.
  at <- x[["_stub_df"]]$rownum_i
  if (length(at) == nrow(source) && any(at > nrow(source))) {
    x[["_data"]] <- x[["_data"]][match(seq_len(max(at)), at), , drop = FALSE]
  }

  # Private characters keep line breaks and the ends of blocks apart from the
  # line ends of the HTML source.
  html <- as.character(gt::as_raw_html(x, inline_css = TRUE))
  html <- gsub("<br[^>]*>", "\uE000", html)
  html <- gsub("(</(p|li|div|h[1-6])>)", "\uE001\\1", html)
  table <- xml2::xml_find_first(
    xml2::read_html(
      html,
      encoding = "UTF-8",
      options = c("RECOVER", "NOERROR", "HUGE")
    ),
    "//table"
  )

  head <- .ttd_cells(table, "./thead/tr[not(contains(@class, 'gt_heading'))]")
  body <- .ttd_cells(table, "./tbody/tr | ./tbody[td]")
  top <- .ttd_cells(table, "./thead/tr[contains(@class, 'gt_heading')]")
  foot <- .ttd_cells(table, "./tfoot/tr")

  # A table without rows prints a message, and no column of row labels.
  no_data <- body[grepl("gt_no_data", body$class), ]
  no_data$part <- rep("no_data", nrow(no_data))
  body <- body[!grepl("gt_no_data", body$class), ]

  # Column names, in printed order.
  box <- x[["_boxhead"]]
  type <- function(name) box$var[box$type == name]
  shown <- c(
    if (isTRUE(option("row_group_as_column"))) type("row_group"),
    type("stub"),
    type("default")
  )
  wide <- max(c(head$col + head$colspan, body$col + body$colspan)) - 1L
  if (nrow(no_data) > 0L && wide == length(type("default"))) {
    shown <- type("default")
  }
  if (wide == length(shown) + 1L) {
    shown <- c(".stub", shown) # made by gt for the labels of summary rows
  }
  if (wide != length(shown)) {
    stop("gt printed ", wide, " columns, not ", length(shown), call. = FALSE)
  }

  # Rows: a group heading is not a row of the data frame.
  is <- function(cells, class) {
    grepl(paste0("(^| )", class, "( |$)"), cells$class)
  }
  heading <- is(body, "gt_group_heading")
  lines <- seq_len(max(c(0L, body$row)))
  drop <- lines %in% body$row[heading]
  number <- cumsum(!drop) + drop
  body$part <- ifelse(heading, "group", "body")
  kind <- rep("body", length(lines))
  kind[body$row[is(body, "gt_summary_row")]] <- "summary"
  kind[body$row[is(body, "gt_grand_summary_row")]] <- "grand_summary"
  group <- rep(NA_character_, length(lines))
  side <- heading | is(body, "gt_stub_row_group")
  for (k in which(side)) {
    to <- if (heading[[k]]) {
      max(lines)
    } else {
      body$row[[k]] + body$rowspan[[k]] - 1
    }
    group[seq(body$row[[k]], to)] <- body$text[[k]]
  }
  group[kind == "grand_summary"] <- NA

  # A cell that covers several rows holds for each of them.
  text <- matrix("", length(lines), wide)
  for (k in which(!heading)) {
    down <- seq(body$row[[k]], length.out = body$rowspan[[k]])
    text[down[down <= length(lines)], body$col[[k]]] <- body$text[[k]]
  }
  label <- if (any(is(body, "gt_stub_row_group"))) 2L else 1L
  indent <- numeric(length(lines))
  first <- !heading & body$col == min(label, wide)
  indent[body$row[first]] <- body$indent[first]
  body$row <- number[body$row]

  top$part <- ifelse(is(top, "gt_subtitle"), "subtitle", "title")
  foot$part <- ifelse(is(foot, "gt_sourcenote"), "source_note", "footnote")
  head$part <- rep("header", nrow(head))
  caption <- xml2::xml_find_first(table, "./caption")
  before <- as.character(unlist(x[["_heading"]]$preheader))
  caption <- if (is.na(caption)) character() else .ttd_text(caption)
  titles <- data.frame(
    type = c(
      rep("preheader", length(before)),
      rep("caption", length(caption)),
      top$part
    ),
    text = c(before, caption, top$text)
  )

  .ttd_finish(
    text = text[!drop, , drop = FALSE],
    names = shown,
    kind = kind[!drop],
    group = group[!drop],
    indent = indent[!drop],
    label = min(label, wide),
    titles = titles,
    cells = rbind(top, head, body, no_data, foot),
    options = data.frame(
      parameter = options$parameter,
      value = vapply(
        options$value,
        function(v) paste(as.character(unlist(v)), collapse = ", "),
        ""
      )
    ),
    source = source
  )
}

# All cells of some rows: place, text, marks, HTML and style.
.ttd_cells <- function(table, path) {
  rows <- xml2::xml_find_all(table, path)
  cells <- lapply(rows, xml2::xml_find_all, "./td | ./th", ns = character())
  count <- lengths(cells)
  nodes <- unlist(lapply(cells, as.list), recursive = FALSE)
  row <- rep(seq_along(rows), count)
  attribute <- function(name) {
    vapply(nodes, function(n) xml2::xml_attr(n, name), "")
  }
  span <- function(name) {
    n <- suppressWarnings(as.integer(attribute(name)))
    ifelse(is.na(n) | n < 1L, 1L, n)
  }
  colspan <- as.integer(span("colspan"))
  rowspan <- as.integer(span("rowspan"))

  # Cells from rows above push the cells of a row to the right.
  col <- integer(length(nodes))
  busy <- list()
  for (k in seq_along(nodes)) {
    r <- row[[k]]
    taken <- if (length(busy) >= r) busy[[r]] else NULL
    at <- 1L
    while (at %in% taken) {
      at <- at + 1L
    }
    col[[k]] <- at
    for (down in seq(r, length.out = rowspan[[k]])) {
      old <- if (length(busy) >= down) busy[[down]] else NULL
      busy[[down]] <- c(old, seq(at, length.out = colspan[[k]]))
    }
  }

  html <- vapply(
    nodes,
    function(n) {
      inside <- paste(as.character(xml2::xml_contents(n)), collapse = "")
      trimws(gsub("\uE000", "<br>", gsub("\uE001", "", inside)))
    },
    ""
  )
  mark <- vapply(
    nodes,
    function(n) {
      if (length(xml2::xml_children(n)) == 0L) {
        return(NA_character_)
      }
      found <- xml2::xml_find_all(
        n,
        ".//span[contains(@class, 'gt_footnote_marks')]",
        ns = character()
      )
      marks <- .ttd_text(found)
      xml2::xml_remove(found)
      for (raised in as.list(xml2::xml_find_all(
        n,
        ".//sup",
        ns = character()
      ))) {
        xml2::xml_text(raised) <- paste0("^", xml2::xml_text(raised))
      }
      if (length(marks) > 0L) paste(marks, collapse = ",") else NA_character_
    },
    ""
  )
  # Most cells look like many others, so each look is worked out once.
  above <- lapply(rows, function(r) {
    c(
      rev(xml2::xml_attr(xml2::xml_parents(r), "style")),
      xml2::xml_attr(r, "style")
    )
  })
  key <- paste(
    vapply(nodes, xml2::xml_name, ""),
    attribute("style"),
    vapply(above, paste, "", collapse = "\n")[row],
    ifelse(grepl("<", html, fixed = TRUE), html, nzchar(html)),
    sep = "\n"
  )
  one <- which(!duplicated(key))
  style <- lapply(one, function(k) .ttd_style(nodes[[k]], above[[row[[k]]]]))
  look <- do.call(rbind, c(list(.ttd_no_style[0L, ]), style))
  look <- look[match(key, key[one]), ]
  text <- vapply(nodes, .ttd_text, "")
  raw <- vapply(nodes, xml2::xml_text, "")
  spaces <- nchar(sub("^[ \n\t]*(\u00A0*).*$", "\\1", raw))
  look$indent <- look$indent + spaces
  data.frame(
    part = rep(NA_character_, length(nodes)),
    row = row,
    col = col,
    rowspan = rowspan,
    colspan = colspan,
    class = ifelse(is.na(class <- attribute("class")), "", class),
    text = text,
    mark = mark,
    html = html,
    look
  )
}

# The text a reader sees, without the marks. An image gives its alt text.
.ttd_text <- function(node) {
  text <- xml2::xml_text(node)
  text <- gsub("[ \t\r\n\u00A0\u2007\u2009]+", " ", text)
  text <- gsub("[\uE000\uE001]", "\n", text)
  text <- gsub(" *\n *", "\n", text)
  text <- gsub("^[ \n]+|[ \n]+$", "", text)
  if (length(node) > 0L && inherits(node, "xml_node") && !nzchar(text)) {
    alt <- xml2::xml_attr(xml2::xml_find_all(node, ".//img"), "alt")
    text <- paste(alt[!is.na(alt)], collapse = " ")
  }
  text
}

.ttd_no_style <- data.frame(
  color = NA_character_,
  background = NA_character_,
  font_family = NA_character_,
  font_size = NA_character_,
  bold = FALSE,
  italic = FALSE,
  underline = FALSE,
  strike = FALSE,
  transform = NA_character_,
  align = NA_character_,
  valign = NA_character_,
  indent = 0,
  border_top = NA_character_,
  border_right = NA_character_,
  border_bottom = NA_character_,
  border_left = NA_character_,
  mixed = FALSE,
  css = NA_character_
)

.ttd_inherited <- c(
  "color",
  "font-family",
  "font-size",
  "font-weight",
  "font-style",
  "text-transform",
  "text-align"
)

# The style of one cell: what it takes from the table and the row, then its own,
# then what the tags inside add. Where pieces of the text differ, the cell keeps
# its own value and `mixed` is TRUE.
.ttd_style <- function(node, above) {
  css <- c("font-size" = "16px", "text-align" = "left")
  for (box in above) {
    one <- .ttd_css(box)
    one <- one[names(one) %in% c(.ttd_inherited, "background-color")]
    css <- .ttd_merge(css, one)
  }
  if (xml2::xml_name(node) == "th") {
    css[c("font-weight", "text-align")] <- c("bold", "center")
  }
  own <- .ttd_css(xml2::xml_attr(node, "style"))
  css <- .ttd_merge(css, own)
  line <- own[names(own) %in% .ttd_line]
  base <- .ttd_look(css, line)

  text <- as.list(xml2::xml_find_all(node, ".//text()", ns = character()))
  text <- text[vapply(text, function(t) nzchar(.ttd_text(t)), NA)]
  depth <- length(xml2::xml_parents(node)) + 1L
  looks <- lapply(text, function(t) {
    tags <- as.list(xml2::xml_parents(t))
    for (tag in rev(tags[seq_len(length(tags) - depth)])) {
      name <- xml2::xml_name(tag)
      one <- c(.ttd_tags[[name]], .ttd_css(xml2::xml_attr(tag, "style")))
      one <- one[names(one) != "vertical-align"]
      # Lines through the text add up from tag to tag.
      line <- c(line, one[names(one) %in% .ttd_line])
      css <- .ttd_merge(css, one)
    }
    .ttd_look(css, line)
  })
  looks <- unique(do.call(rbind, looks))
  if (is.null(looks)) {
    looks <- base
  }
  same <- vapply(looks, function(v) length(unique(v)) == 1L, NA)
  base[same] <- looks[1L, same]
  base$mixed <- !all(same)
  base$css <- xml2::xml_attr(node, "style")
  base
}

.ttd_tags <- list(
  strong = c("font-weight" = "bold"),
  b = c("font-weight" = "bold"),
  em = c("font-style" = "italic"),
  i = c("font-style" = "italic"),
  u = c("text-decoration" = "underline"),
  s = c("text-decoration" = "line-through"),
  del = c("text-decoration" = "line-through"),
  strike = c("text-decoration" = "line-through")
)

# The sizes browsers give to the size words of CSS.
.ttd_sizes <- c(
  "xx-small" = "9px",
  "x-small" = "10px",
  small = "13px",
  medium = "16px",
  large = "18px",
  "x-large" = "24px",
  "xx-large" = "32px",
  smaller = "83.33%",
  larger = "120%"
)

.ttd_merge <- function(css, one) {
  one <- one[!one %in% "inherit"]
  one <- one[!(names(one) == "background-color" & one %in% "transparent")]
  size <- one["font-size"]
  if (size %in% names(.ttd_sizes)) {
    one["font-size"] <- size <- .ttd_sizes[[size]]
  }
  if (grepl("^[0-9.]+(%|em)$", size)) {
    share <- .ttd_number(size) / if (grepl("%$", size)) 100 else 1
    now <- css[["font-size"]]
    unit <- sub("^[0-9.]+", "", now)
    one["font-size"] <- paste0(round(.ttd_number(now) * share, 2), unit)
  }
  css[names(one)] <- one
  css
}

.ttd_look <- function(css, line) {
  get <- function(name) unname(css[name])
  border <- function(side) {
    part <- css[paste(
      "border",
      side,
      c("width", "style", "color"),
      sep = "-"
    )]
    if (
      part[[2L]] %in% c(NA, "none", "hidden") || part[[1L]] %in% c("0", "0px")
    ) {
      return(NA_character_)
    }
    paste(part[!is.na(part)], collapse = " ")
  }
  weight <- get("font-weight")
  out <- .ttd_no_style
  out$color <- get("color")
  out$background <- get("background-color")
  out$font_family <- get("font-family")
  out$font_size <- get("font-size")
  out$bold <- weight %in% c("bold", "bolder", "600", "700", "800", "900")
  out$italic <- get("font-style") %in% c("italic", "oblique")
  out$underline <- any(grepl("underline", line))
  out$strike <- any(grepl("line-through", line))
  out$transform <- get("text-transform")
  out$align <- get("text-align")
  out$valign <- get("vertical-align")
  out$indent <- .ttd_number(get("text-indent")) +
    .ttd_number(get("padding-left"))
  out$border_top <- border("top")
  out$border_right <- border("right")
  out$border_bottom <- border("bottom")
  out$border_left <- border("left")
  out
}

.ttd_line <- c("text-decoration", "text-decoration-line")

.ttd_number <- function(x) {
  n <- suppressWarnings(as.numeric(sub("^(-?[0-9.]+).*$", "\\1", x)))
  if (is.na(n)) 0 else n
}

# A style attribute as a named vector, with the short forms written out.
.ttd_css <- function(x) {
  if (is.na(x)) {
    return(character())
  }
  # A `;` or `:` inside quotes or brackets, as in an image, does not split.
  x <- gsub(
    ";(?=(?:[^'\"]*['\"][^'\"]*['\"])*[^'\"]*$)",
    "\uE002",
    x,
    perl = TRUE
  )
  parts <- strsplit(x, "\uE002", fixed = TRUE)[[1L]]
  parts <- parts[grepl(":", parts, fixed = TRUE)]
  name <- tolower(trimws(sub(":.*$", "", parts)))
  value <- trimws(sub("^[^:]*:", "", parts))
  value <- trimws(sub("!important$", "", value))
  out <- character()
  sides <- c("top", "right", "bottom", "left")
  for (k in seq_along(name)) {
    n <- name[[k]]
    v <- value[[k]]
    word <- strsplit(v, " +(?![^(]*\\))", perl = TRUE)[[1L]]
    if (n == "background") {
      n <- "background-color"
    } else if (
      n == "border" || grepl("^border-(top|right|bottom|left)$", n)
    ) {
      at <- if (n == "border") sides else sub("border-", "", n)
      size <- grepl("^[0-9.]+[a-z]*$|^(thin|medium|thick)$", word)
      form <- word %in%
        c("none", "hidden", "solid", "dashed", "dotted", "double")
      set <- c(
        width = c(word[size], NA)[[1L]],
        style = c(word[form], "none")[[1L]],
        color = c(word[!size & !form], NA)[[1L]]
      )
      for (s in at) {
        out[paste("border", s, names(set), sep = "-")] <- set
      }
      next
    } else if (grepl("^border-(width|style|color)$", n) || n == "padding") {
      four <- word[list(rep(1, 4), c(1, 2, 1, 2), c(1, 2, 3, 2), 1:4)[[
        min(length(word), 4L)
      ]]]
      n <- if (n == "padding") {
        paste0("padding-", sides)
      } else {
        paste0("border-", sides, sub("border", "", n))
      }
      out[n] <- four
      next
    }
    out[n] <- v
  }
  out
}

# rtables and rlistings -----------------------------------------------------

.ttd_rtables <- function(x) {
  form <- formatters::matrix_form(
    x,
    indent_rownames = TRUE,
    expand_newlines = FALSE
  )
  n_head <- attr(form, "nrow_header")
  text <- form$strings
  wide <- ncol(text)
  tall <- nrow(text) - n_head
  depth <- nchar(sub("^( *).*$", "\\1", text[n_head + seq_len(tall), 1L]))
  # A mark is written as "text {1}".
  pattern <- "(?: *\\{([^{}]+)\\})+$"
  has <- grepl(pattern, text, perl = TRUE) & length(form$ref_footnotes) > 0L
  mark <- array(NA_character_, dim(text))
  mark[has] <- gsub(
    "\\} *\\{",
    ",",
    sub(
      "^.*?\\{([^{}]+(?:\\} *\\{[^{}]+)*)\\}$",
      "\\1",
      text[has],
      perl = TRUE
    )
  )
  text[has] <- sub(pattern, "", text[has], perl = TRUE)
  text[] <- gsub("^[ \u00A0]+|[ \u00A0]+$", "", text)

  info <- form$row_info
  type <- if (is.null(info$node_class)) "" else info$node_class
  type <- rep_len(type, tall)
  kind <- ifelse(
    type == "LabelRow",
    "label",
    ifelse(type == "ContentRow", "content", "body")
  )
  names <- if (inherits(x, "listing_df")) {
    rlistings::listing_dispcols(x)
  } else {
    path <- lapply(rtables::col_paths(x), function(p) {
      paste(p[seq_along(p) %% 2L == 0L], collapse = ".")
    })
    c(".label", unlist(path))
  }
  names[!nzchar(names)] <- "column"
  names <- make.unique(names)

  # Header cells are repeated under a span; the first one holds it.
  span <- form$spans
  show <- form$display
  place <- which(array(show, dim(text)), arr.ind = TRUE)
  place <- place[order(place[, 1L], place[, 2L]), , drop = FALSE]
  look <- .ttd_no_style[rep(1L, nrow(place)), ]
  look$align <- form$aligns[place]
  is_head <- place[, 1L] <= n_head
  label <- !is_head & place[, 2L] == 1L
  look$indent[label] <- depth[place[label, 1L] - n_head]
  cells <- data.frame(
    part = ifelse(is_head, "header", "body"),
    row = place[, 1L] - ifelse(is_head, 0L, n_head),
    col = place[, 2L],
    rowspan = 1L,
    colspan = as.integer(span[place]),
    class = "",
    text = text[place],
    mark = mark[place],
    html = NA_character_,
    look
  )

  notes <- function(text, part, mark = NA_character_) {
    n <- length(text)
    data.frame(
      part = rep(part, n),
      row = seq_len(n),
      col = rep(1L, n),
      rowspan = rep(1L, n),
      colspan = rep(wide, n),
      class = rep("", n),
      text = as.character(text),
      mark = rep_len(mark, n),
      html = rep(NA_character_, n),
      .ttd_no_style[rep(1L, n), ]
    )
  }
  lines <- function(x) as.character(x)[nzchar(x)]
  ref <- form$ref_footnotes
  title <- rbind(
    notes(lines(form$main_title), "title"),
    notes(lines(form$subtitles), "subtitle"),
    notes(lines(form$page_titles), "page_title")
  )
  .ttd_finish(
    text = text[n_head + seq_len(tall), , drop = FALSE],
    names = names,
    kind = kind,
    group = rep(NA_character_, tall),
    indent = depth,
    label = 1L,
    titles = data.frame(type = title$part, text = title$text),
    cells = rbind(
      title,
      cells,
      notes(
        sub("^\\{[^{}]+\\} - ", "", ref),
        "footnote",
        sub("^\\{([^{}]+)\\}.*$", "\\1", ref)
      ),
      notes(lines(form$main_footer), "source_note"),
      notes(lines(form$prov_footer), "provenance")
    )
  )
}

# Both ----------------------------------------------------------------------

.ttd_finish <- function(
  text,
  names,
  kind,
  group,
  indent,
  label,
  titles,
  cells,
  options = NULL,
  source = NULL
) {
  wide <- length(names)
  columns <- .ttd_columns(cells[cells$part == "header", ], names)
  indent <- match(indent, sort(unique(indent))) - 1L
  parent <- vapply(
    seq_along(indent),
    function(k) {
      above <- seq_len(k - 1L)
      # A row of another group is no parent.
      above <- above[
        indent[above] < indent[[k]] & group[above] %in% group[[k]]
      ]
      if (length(above) > 0L) text[[max(above), label]] else NA_character_
    },
    ""
  )
  df <- data.frame(
    .row_type = kind,
    .group = group,
    .parent = parent,
    .indent = indent
  )
  for (k in seq_len(wide)) {
    df[[names[[k]]]] <- structure(text[, k], label = columns$label[[k]])
  }

  # One line per note and per place of its mark.
  is_note <- cells$part %in% c("footnote", "source_note", "provenance")
  marked <- cells[!is_note & !is.na(cells$mark), ]
  place <- strsplit(marked$mark, " *, *")
  notes <- lapply(which(is_note), function(k) {
    at <- which(vapply(place, function(m) cells$mark[[k]] %in% m, NA))
    out <- data.frame(
      type = cells$part[[k]],
      mark = cells$mark[[k]],
      text = cells$text[[k]]
    )
    if (length(at) == 0L) {
      return(cbind(out, part = NA_character_, row = NA_integer_, column = NA))
    }
    cbind(
      out[rep(1L, length(at)), ],
      part = marked$part[at],
      row = marked$row[at],
      column = ifelse(
        marked$part[at] %in% c("header", "body"),
        names[marked$col[at]],
        NA
      )
    )
  })
  none <- data.frame(
    type = character(),
    mark = character(),
    text = character(),
    part = character(),
    row = integer(),
    column = character()
  )
  notes <- do.call(rbind, c(list(none), notes))

  cells$column <- ifelse(
    cells$part %in% c("header", "body"),
    names[cells$col],
    NA
  )
  first <- c("part", "row", "column", "rowspan", "colspan", "text", "mark")
  cells <- cells[c(first, setdiff(names(cells), c(first, "col", "class")))]
  rownames(notes) <- rownames(cells) <- rownames(titles) <- NULL

  attr(df, "titles") <- titles
  attr(df, "columns") <- columns
  attr(df, "footnotes") <- notes
  attr(df, "cells") <- cells
  attr(df, "options") <- options
  attr(df, "source") <- source
  df
}

# One line per column: its label, its N, and the headings above it.
.ttd_columns <- function(head, names) {
  wide <- length(names)
  tall <- max(c(0L, head$row))
  grid <- matrix(NA_integer_, tall, wide)
  for (k in seq_len(nrow(head))) {
    down <- seq(head$row[[k]], length.out = head$rowspan[[k]])
    across <- seq(head$col[[k]], length.out = head$colspan[[k]])
    grid[down[down <= tall], across[across <= wide]] <- k
  }
  # rtables prints the counts in a header row of their own.
  stack <- lapply(seq_len(wide), function(j) {
    text <- head$text[unique(rev(grid[, j]))]
    count <- grepl("^\\(?[Nn] *= *[0-9,]+\\)?$", text)
    for (k in which(count)) {
      if (k < length(text)) {
        text[[k + 1L]] <- sub(
          "^\n",
          "",
          paste0(text[[k + 1L]], "\n", text[[k]])
        )
      }
    }
    if (length(text) > 1L) {
      text <- text[!(count & seq_along(text) < length(text))]
    }
    c(text[1L], text[-1L][nzchar(text[-1L])])
  })
  label <- vapply(stack, function(s) s[[1L]], "")
  pattern <- "(?s)^.*?\\b[Nn] *= *([0-9][0-9,]*).*$"
  big_n <- vapply(
    stack,
    function(s) {
      hit <- grep(pattern, s, perl = TRUE, value = TRUE)
      if (length(hit) == 0L) {
        return(NA_integer_)
      }
      as.integer(gsub(",", "", sub(pattern, "\\1", hit[[1L]], perl = TRUE)))
    },
    1L
  )
  out <- data.frame(column = names, label = label, big_n = big_n)
  for (k in seq_len(max(lengths(stack)) - 1L)) {
    out[[paste0("spanner_", k)]] <- vapply(stack, function(s) s[k + 1L], "")
  }
  out
}

# nocov end
