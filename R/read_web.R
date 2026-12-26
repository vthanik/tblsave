# read_web.R: tables from packages that write HTML with style sheets.
#
# A style sheet names cells by class, place in the row and more. juicyjuice,
# which gt uses too, writes those rules into `style` attributes. What is left
# is put into the form that .read_html_table() reads.

# The look of a table without one of its own: a simple page's thin lines.
.web_look <- "
  table { font-size: 14px; }
  td, th { padding: 5px; line-height: 1.4; vertical-align: top;
    border-top: 1px solid #ddd; }
  thead th { vertical-align: bottom; border-top: 0;
    border-bottom: 2px solid #ddd; }
"

# What a browser does before any style sheet.
.web_base <- "td, th { padding: 1px; vertical-align: middle; }"

# Every table in `html`, in a list when there are several. `css` goes under
# the style sheets that `html` brings itself.
.read_web <- function(
  html,
  css,
  call,
  is_title = \(rows) logical(length(rows)),
  is_group = \(rows) logical(length(rows))
) {
  css <- paste0("<style>", .web_base, css, "</style>")
  html <- paste0(css, paste(html, collapse = "\n"))
  doc <- .parse_html(juicyjuice::css_inline(enc2utf8(html)))
  tables <- xml2::xml_find_all(doc, "//table[not(.//table)]")
  if (length(tables) == 0L) {
    cli::cli_abort(
      "There is no table in {.arg x}.",
      class = "tblsave_error_input",
      call = call
    )
  }
  if (!is.na(xml2::xml_find_first(doc, "//table[.//table]"))) {
    .lose("approximated", "tables side by side, saved one after the other")
  }
  .web_losses(doc)
  for (table in tables) {
    .web_rows(table)
    .web_styles(table)
    .web_widths(table)
  }
  doc <- .fold_blocks(doc)
  out <- lapply(tables, \(table) {
    look <- .css_parse(xml2::xml_attr(table, "style"))
    width <- if ("width" %in% names(look)) look[["width"]] else "auto"
    if (width != "100%") {
      .web_place(look, xml2::xml_attr(table, "class", default = ""))
    }
    args <- .read_html_table(table, is_title, is_group)
    .finish(args, table, width)
  })
  if (length(out) == 1L) out[[1L]] else out
}

# Parts that only a web page has.
.web_losses <- function(doc) {
  has <- function(path) !is.na(xml2::xml_find_first(doc, path))
  if (has("//table[contains(@class, 'hover')]")) {
    .lose("dropped", "the colour of a row under the mouse")
  }
  if (has("//table//*[@data-toggle]")) {
    .lose("dropped", "a text that shows under the mouse")
  }
  if (has("//div[contains(@style, 'overflow')][.//table]")) {
    .lose("dropped", "the scroll box around the table")
  }
  if (has("//table//i[@class and not(node())]")) {
    .lose("dropped", "an icon from a web font")
  }
}

# kableExtra centres a table with margins; without them it asked for the left.
.web_place <- function(look, class) {
  auto <- look[c("margin-left", "margin-right")] %in% "auto"
  if (auto[[1L]] && !auto[[2L]]) {
    .side("right")
  } else if (!auto[[1L]] && (auto[[2L]] || grepl("^ ?(table|light)", class))) {
    .side("left")
  }
}

# Heading rows into <thead>, notes to the end, and real numbers of columns.
.web_rows <- function(table) {
  # table1 opens its notes inside the heading.
  for (foot in xml2::xml_find_all(table, "./thead/tfoot")) {
    xml2::xml_add_child(table, foot)
    xml2::xml_remove(foot)
  }
  rows <- xml2::xml_find_all(table, "./tr | ./tbody/tr")
  if (is.na(xml2::xml_find_first(table, "./thead"))) {
    heading <- xml2::xml_find_lgl(rows, "boolean(th) and not(td)")
    heading <- rows[cumsum(!heading) == 0L]
    if (length(heading) > 0L && length(heading) < length(rows)) {
      head <- xml2::xml_add_child(table, "thead", .where = 0L)
      for (row in heading) {
        xml2::xml_add_child(head, row)
        xml2::xml_remove(row)
      }
    }
  }
  # A note may say it spans "100%" of the columns.
  wide <- xml2::xml_find_all(table, ".//*[@colspan='100%']")
  if (length(wide) > 0L) {
    other <- xml2::xml_find_all(table, ".//tr[not(*[@colspan='100%'])]")
    xml2::xml_set_attr(wide, "colspan", max(.html_reach(other)))
  }
}

# How many columns each row reaches.
.html_reach <- function(rows) {
  cells <- .html_cells(rows, 0L)
  max(1L, cells$j + cells$cs - 1L)
}

# Styles that are not in a `style` attribute, or not as plain values.
.web_styles <- function(table) {
  nodes <- xml2::xml_find_all(table, "descendant-or-self::*")
  own <- xml2::xml_attr(nodes, "style", default = "")
  own <- .css_variables(own, own[[1L]])

  # Old HTML attributes; a style sheet wins over them.
  tag <- xml2::xml_name(nodes)
  part <- tag %in%
    c("table", "caption", "thead", "tbody", "tfoot", "tr", "td", "th", "col")
  hint <- function(name, css, ok) {
    value <- xml2::xml_attr(nodes, name)
    value[!part | !grepl(ok, value, ignore.case = TRUE)] <- NA
    if (name == "width") {
      value <- sub("^([0-9.]+)$", "\\1px", value)
    }
    ifelse(is.na(value), "", paste0(css, ":", value, ";"))
  }
  border <- xml2::xml_attr(table, "border")
  own <- paste0(
    if (grepl("^[1-9]", border)) {
      ifelse(tag %in% c("td", "th"), "border:1px solid #808080;", "")
    },
    hint("align", "text-align", "^(left|center|right|justify)$"),
    hint("valign", "vertical-align", "^(top|middle|bottom)$"),
    hint("bgcolor", "background-color", "."),
    hint("width", "width", "^[0-9.]+(px|%)?$"),
    own
  )

  # modelsummary draws a line in kableExtra tables as a sharp shadow below.
  own <- gsub(
    "box-shadow: *0(?:px)? ([0-9.]+px) *(;|$)",
    "border-bottom: \\1 solid\\2",
    own,
    perl = TRUE
  )

  # A box that fills its cell gives the cell its look. A box as long as its
  # number is large is a bar; paper gets its colour behind the text.
  box <- tag == "span" & grepl("display: *block", own)
  xml2::xml_set_name(nodes[box], "div")
  bar <- tag == "span" &
    grepl("inline-block", own) &
    grepl("width: *[0-9]", own)
  if (any(bar)) {
    .lose(
      "approximated",
      "a bar behind a number, saved as a colour behind its text"
    )
    own[bar] <- vapply(
      own[bar],
      \(s) {
        css <- .css_parse(s)
        css <- css[names(css) %in% c("background-color", "color")]
        paste0(names(css), ":", css, collapse = ";")
      },
      ""
    )
  }
  said <- nzchar(own)
  xml2::xml_set_attr(nodes[said], "style", own[said])
}

# Put values in place of `var(--name)`. Variables are looked up in the same
# element, then in the table.
# ponytail: not in the rows between; no supported package sets one there.
.css_variables <- function(styles, table) {
  todo <- which(grepl("--", styles, fixed = TRUE))
  if (length(todo) == 0L) {
    return(styles)
  }
  above <- .css_parse(table)
  first <- unique(styles[todo])
  new <- vapply(
    first,
    \(s) {
      own <- .css_parse(s)
      known <- above
      known[names(own)] <- own
      css <- .css_parse(.css_value(s, known))
      is_var <- startsWith(names(css), "--")
      css <- c(css[!is_var], .css_drawn_lines(css[is_var]))
      paste0(names(css), ":", css, collapse = ";")
    },
    ""
  )
  styles[todo] <- new[match(styles[todo], first)]
  styles
}

# `x` with its variables and simple sums worked out.
.css_value <- function(x, known) {
  var <- "var\\(\\s*(--[\\w-]+)\\s*(?:,((?:[^()]|\\([^()]*\\))*))?\\)"
  # A variable may name another; one that names itself stops here.
  for (step in 1:200) {
    at <- regexpr(var, x, perl = TRUE)
    if (at < 0L) {
      break
    }
    from <- attr(at, "capture.start")
    text <- substring(x, from, from + attr(at, "capture.length") - 1L)
    regmatches(x, at) <- if (text[[1L]] %in% names(known)) {
      known[[text[[1L]]]]
    } else {
      trimws(text[[2L]])
    }
  }
  # `calc(1 * 0.1em)` and `calc(8px / 2)`.
  sum <- "calc\\(\\s*([0-9.]+)([a-z%]*)\\s*([*/])\\s*([0-9.]+)([a-z%]*)\\s*\\)"
  at <- gregexpr(sum, x)
  regmatches(x, at) <- lapply(regmatches(x, at), \(found) {
    part <- \(n) sub(sum, paste0("\\", n), found)
    a <- as.numeric(part(1L))
    b <- as.numeric(part(4L))
    paste0(ifelse(part(3L) == "*", a * b, a / b), part(2L), part(5L))
  })
  x
}

# tinytable draws its lines beside the cell, from variables of the cell.
.css_drawn_lines <- function(vars) {
  out <- character()
  for (side in .sides) {
    get <- \(what) vars[[paste0("--", what, "-", side)]]
    if (identical(unname(vars[paste0("--border-", side)]), "1")) {
      out[[paste0("border-", side)]] <- paste(
        get("line-width"),
        get("line-type"),
        get("line-color")
      )
    }
  }
  out
}

# Column widths that are written on the cells.
.web_widths <- function(table) {
  if (!is.na(xml2::xml_find_first(table, "./col | ./colgroup"))) {
    return()
  }
  cells <- .html_cells(
    xml2::xml_find_all(table, "./thead/tr | ./tr | ./tbody/tr"),
    0L
  )
  style <- xml2::xml_attr(cells$nodes, "style", default = "")
  at <- which(cells$cs == 1L & grepl("(^|;) *width *:", style))
  at <- at[!duplicated(cells$j[at])]
  if (length(at) == 0L) {
    return()
  }
  width <- character(max(cells$j + cells$cs - 1L))
  width[cells$j[at]] <- vapply(
    style[at],
    \(s) paste0("width:", .css_parse(s)[["width"]]),
    ""
  )
  group <- xml2::xml_add_child(table, "colgroup", .where = 0L)
  for (w in width) {
    xml2::xml_add_child(group, "col", style = w)
  }
}

# ---- Packages ----

#' @export
.to_tabular.html <- function(x, call) .read_web(x, "", call)

# kable, and kableExtra, which adds styles to one.
#' @export
.to_tabular.knitr_kable <- function(x, call) {
  format <- attr(x, "format") %||% "none"
  if (format %in% c("pipe", "markdown")) {
    x <- .markdown_table(x)
  } else if (format != "html") {
    cli::cli_abort(
      c(
        "A kable of format {.val {format}} cannot be saved.",
        "i" = "Make it with {.code format = \"html\"}."
      ),
      class = "tblsave_error_input",
      call = call
    )
  }
  group <- \(rows) !is.na(xml2::xml_attr(rows, "grouplength"))
  .read_web(x, .kable_css(x), call, is_group = group)
}

# The two style sheets that kableExtra loads on a page.
.kable_css <- function(x) {
  files <- system.file(
    c(
      "bootstrapTable-3.3.7/bootstrapTable.min.css",
      "lightable-0.0.1/lightable.css"
    ),
    package = "kableExtra"
  )
  named <- grepl("<table[^>]* class=[\"'][^\"']*(table|lightable)", x[[1L]])
  if (!named || !all(nzchar(files))) {
    return(.web_look)
  }
  css <- unlist(lapply(files, readLines, warn = FALSE))
  # tabular has no height for heading rows; space around the text gives the
  # 56 pixels of the "material" themes.
  high <- paste(
    ".lightable-material th, .lightable-material-dark th",
    "{ height: auto; padding: 20px 16px; }"
  )
  base <- "table { font-size: 14px; line-height: 1.4; }"
  paste(c(base, css, high), collapse = "\n")
}

.markdown_table <- function(lines) {
  html <- function(x) {
    commonmark::markdown_html(x, extensions = c("table", "strikethrough"))
  }
  lines <- unlist(strsplit(as.character(lines), "\n", fixed = TRUE))
  title <- grep("^Table: ", lines)
  out <- html(if (length(title) > 0L) lines[-title] else lines)
  if (length(title) > 0L) {
    text <- html(sub("^Table: ", "", lines[title]))
    text <- gsub("^<p>|</p>\\s*$", "", text)
    out <- sub("<table>", paste0("<table><caption>", text, "</caption>"), out)
  }
  out
}

#' @export
.to_tabular.formattable <- function(x, call) {
  if (!is.data.frame(x)) {
    return(.to_tabular.default(x, call))
  }
  html <- as.character(format(x))
  .read_web(html, .kable_css(html), call)
}

# xtable's own HTML has a box around every cell. Its lines are those that it
# draws in LaTeX: above and below the heading, below the last row, and where
# the alignment has a bar.
#' @export
.to_tabular.xtable <- function(x, call) {
  .need("xtable", "1.8-8", call)
  html <- print(
    x,
    type = "html",
    print.results = FALSE,
    comment = FALSE,
    html.table.attributes = ""
  )
  rows <- getOption("xtable.hline.after", c(-1, 0, nrow(x))) + 1
  css <- c(
    if (0 %in% rows) "tr:first-of-type > th { border-top: 1px solid #000; }",
    sprintf(
      "tr:nth-of-type(%d) > * { border-bottom: 1px solid #000; }",
      as.integer(unique(rows[rows > 0]))
    ),
    .xtable_bars(x)
  )
  base <- "td, th { padding: 3px 6px; } caption { color: #000; }"
  .read_web(html, paste(c(base, css), collapse = "\n"), call)
}

.xtable_bars <- function(x) {
  align <- attr(x, "align")
  if (!getOption("xtable.include.rownames", TRUE)) {
    # The first entry with a letter is the one for the row names.
    name <- grep("[[:alpha:]]", align)[[1L]]
    align <- align[-name]
  }
  bar <- grepl("|", align, fixed = TRUE)
  column <- cumsum(!bar)
  c(
    if (any(column[bar] == 0L)) {
      "tr > *:first-child { border-left: 1px solid #000; }"
    },
    sprintf(
      "tr > *:nth-child(%d) { border-right: 1px solid #000; }",
      unique(column[bar & column > 0L])
    )
  )
}

#' @export
.to_tabular.table1 <- function(x, call) {
  .need("table1", "1.5.1", call)
  file <- system.file(
    "table1_defaults_1.0/table1_defaults.css",
    package = "table1"
  )
  .read_web(as.character(x), paste(readLines(file), collapse = "\n"), call)
}

#' @export
.to_tabular.htmlTable <- function(x, call) {
  # The caption is the only heading row without a heading cell.
  title <- \(rows) xml2::xml_find_lgl(rows, "count(*) = 1 and boolean(td)")
  # Its weight for all headings, which prints as bold.
  html <- gsub("font-weight: 900", "font-weight: bold", x, fixed = TRUE)
  .read_web(html, "td, th { padding: 2px 5px; }", call, title)
}

# The class name of tables::tabular().
#' @export
.to_tabular.tabular <- function(x, call) {
  .need("tables", "0.9.36", call)
  # The padding tells .decimal_columns() to line numbers up.
  html <- tables::toHTML(
    x,
    options = list(
      doCSS = TRUE,
      HTMLleftpad = TRUE,
      HTMLrightpad = TRUE,
      HTMLminus = TRUE
    )
  )
  # Its thick lines would touch the text.
  .read_web(html, "td, th { padding: 3px 1px; }", call)
}

# tinytable, and modelsummary, which makes one.
#' @export
.to_tabular.tinytable <- function(x, call) {
  .need("tinytable", "0.20.0", call)
  if (x@html_engine == "tabulator" || length(x@html_interactive) > 0L) {
    .lose("dropped", "the interactive features of the table")
    x@html_interactive <- list()
    x <- tinytable::theme_html(x, engine = "tinytable")
  }
  bootstrap <- x@html_engine == "bootstrap"
  # The other engine's portable form is a download.
  x <- tinytable::theme_html(x, portable = !bootstrap)
  .read_web(
    tinytable::save_tt(x, "html"),
    if (bootstrap) .kable_css("<table class='table'>") else "",
    call
  )
}

#' @export
.to_tabular.arsenal_table <- function(x, call) {
  .to_tabular(summary(x), call)
}

#' @export
.to_tabular.summary.arsenal_table <- function(x, call) {
  .need("knitr", "1.53", call)
  parts <- as.data.frame(x, text = "html", list.ok = TRUE)
  parts <- parts[vapply(parts, nrow, 1L) > 0L]
  out <- lapply(seq_along(parts), \(k) {
    html <- knitr::kable(
      parts[[k]],
      format = "html",
      caption = if (length(x$title) >= k) x$title[[k]],
      align = attr(parts[[k]], "align"),
      row.names = FALSE,
      escape = FALSE
    )
    tests <- attr(parts[[k]], "tests")
    if (length(tests) > 0L) {
      notes <- paste0("<tr><td colspan='100%'>", tests, "</td></tr>")
      notes <- c("<tfoot>", notes, "</tfoot></table>")
      html <- sub("</table>", paste(notes, collapse = ""), html, fixed = TRUE)
    }
    .read_web(html, .web_look, call)
  })
  if (length(out) == 1L) out[[1L]] else out
}

#' @export
.to_tabular.TableOne <- function(x, call) {
  .need("knitr", "1.53", call)
  text <- print(x, printToggle = FALSE)
  .to_tabular(knitr::kable(text, format = "html"), call)
}
