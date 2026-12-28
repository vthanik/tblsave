# html_table.R: an HTML table with its styles written inline, as the
# arguments of `tabular::new_tabular()`.

# Collects distinct looks; a cell or a piece of text holds a row number.
.style_book <- function() {
  keys <- character()
  looks <- list()
  id <- function(look) {
    look <- Filter(\(v) !is.null(v) && !is.na(v[[1L]]), look)
    if (length(look) == 0L) {
      return(NA_integer_)
    }
    look <- look[order(names(look))]
    key <- paste(names(look), unlist(look), sep = "=", collapse = ";")
    at <- match(key, keys)
    if (is.na(at)) {
      at <- length(keys) + 1L
      keys[[at]] <<- key
      looks[[at]] <<- look
    }
    at
  }
  # The same look with one more property.
  with <- function(at, name, value) {
    look <- if (is.na(at)) list() else looks[[at]]
    look[[name]] <- value
    id(look)
  }
  table <- function() {
    if (length(looks) == 0L) {
      return(NULL)
    }
    names <- unique(unlist(lapply(looks, names)))
    columns <- lapply(names, \(n) {
      unlist(lapply(looks, \(l) if (is.null(l[[n]])) NA else l[[n]]))
    })
    as.data.frame(stats::setNames(columns, names))
  }
  list(id = id, with = with, table = table)
}

.root_look <- function() {
  list(
    color = "#000000",
    under = "#FFFFFF",
    font_family = "Arial",
    font_size = 12,
    bold = FALSE,
    italic = FALSE,
    underline = FALSE,
    strike = FALSE,
    align = "left",
    transform = "none",
    small_caps = FALSE,
    wrap = TRUE,
    pre = FALSE,
    indent = 0
  )
}

# xml2 drops blank text by default, and with it the space in `<b>a</b> <i>b</i>`.
.parse_html <- function(html) {
  xml2::read_html(
    html,
    options = c("RECOVER", "NOERROR", "NOWARNING", "NONET")
  )
}

# The cells of `rows` (a node set of <tr>): their nodes, where they start and
# how far they reach.
.html_cells <- function(rows, from) {
  counts <- vapply(rows, \(r) length(xml2::xml_find_all(r, "./td|./th")), 1L)
  nodes <- xml2::xml_find_all(rows, "./td|./th", flatten = TRUE)
  span <- function(name) {
    n <- suppressWarnings(as.integer(xml2::xml_attr(nodes, name)))
    ifelse(is.na(n) | n < 1L, 1L, n)
  }
  rs <- span("rowspan")
  cs <- span("colspan")
  i <- rep.int(seq_along(rows), counts)
  rs <- pmin(rs, length(rows) - i + 1L)
  j <- integer(length(i))
  # Columns that a cell from a row above still covers, as the last row.
  held <- integer()
  row <- 0L
  col <- 1L
  for (k in seq_along(i)) {
    if (i[[k]] != row) {
      row <- i[[k]]
      col <- 1L
    }
    while (col <= length(held) && held[[col]] >= row) {
      col <- col + 1L
    }
    j[[k]] <- col
    reach <- seq.int(col, length.out = cs[[k]])
    if (rs[[k]] > 1L) {
      held[setdiff(seq_len(max(reach)), seq_along(held))] <- 0L
      held[reach] <- row + rs[[k]] - 1L
    }
    col <- col + cs[[k]]
  }
  list(nodes = nodes, i = i + from, j = j, rs = rs, cs = cs)
}

# `table` is the <table> node, with a class test for its heading rows.
# Returns the arguments of new_tabular(), without `page`.
.read_html_table <- function(
  table,
  is_title = \(rows) logical(length(rows)),
  is_group = is_title
) {
  styles <- .style_book()
  root <- .css_look(.css_parse(xml2::xml_attr(table, "style")), .root_look())
  sections <- list(
    thead = xml2::xml_find_all(table, "./thead/tr"),
    tbody = xml2::xml_find_all(table, "./tr | ./tbody/tr | ./tbody[td]"),
    tfoot = xml2::xml_find_all(table, "./tfoot/tr")
  )
  size <- lengths(sections)
  start <- c(0L, cumsum(size))
  nr <- sum(size)

  parts <- lapply(1:3, \(s) .html_cells(sections[[s]], start[[s]]))
  field <- function(name) unlist(lapply(parts, `[[`, name))
  i <- field("i")
  j <- field("j")
  rs <- field("rs")
  cs <- field("cs")
  nc <- max(j + cs - 1L)
  nodes <- unlist(lapply(parts, \(p) as.list(p$nodes)), recursive = FALSE)

  # A look is worked out once for each distinct chain of style attributes.
  section_look <- lapply(names(sections), \(s) {
    .css_look(
      .css_parse(xml2::xml_attr(
        xml2::xml_find_first(table, paste0("./", s)),
        "style"
      )),
      root
    )
  })
  row_style <- unlist(
    lapply(sections, xml2::xml_attr, "style"),
    use.names = FALSE
  )
  row_section <- rep.int(1:3, size)
  row_key <- paste(row_section, row_style)
  row_looks <- list()
  for (k in which(!duplicated(row_key))) {
    row_looks[[row_key[[k]]]] <- .css_look(
      .css_parse(row_style[[k]]),
      section_look[[row_section[[k]]]]
    )
  }
  cell_style <- unlist(lapply(parts, \(p) xml2::xml_attr(p$nodes, "style")))
  tag <- unlist(lapply(parts, \(p) xml2::xml_name(p$nodes)))
  cell_key <- paste(row_key[i], tag, cell_style, sep = "\r")
  uniq <- which(!duplicated(cell_key))
  looks <- lapply(uniq, \(k) {
    .css_look(
      .tag_css(tag[[k]], .css_parse(cell_style[[k]])),
      row_looks[[row_key[[i[[k]]]]]]
    )
  })
  look <- match(cell_key, cell_key[uniq])

  edges <- .collapse_borders(
    nr,
    nc,
    i,
    j,
    rs,
    cs,
    look,
    looks,
    row_looks[row_key],
    section_look,
    start,
    root
  )

  # Text. Cells without elements inside are read together.
  nested <- unlist(lapply(parts, \(p) {
    if (length(p$nodes) > 0L) xml2::xml_find_lgl(p$nodes, "boolean(*)")
  }))
  text <- unlist(lapply(parts, \(p) xml2::xml_text(p$nodes)))
  shape <- vapply(
    looks,
    \(l) l$transform != "none" || l$small_caps || l$pre || .is_hidden(l),
    NA
  )[look]
  room <- .column_room(table, nc, j, cs, text, looks, look)
  text <- as.list(gsub(
    "^[ \t\r\n\f]+|[ \t\r\n\f]+$",
    "",
    gsub("[ \t\r\n\f]+", " ", text)
  ))
  spanner <- vector("list", length(text))
  for (k in which(nested | shape)) {
    # gt and others draw the line below a spanner on a box inside the cell;
    # tidytlg does so around titles and notes.
    box <- xml2::xml_find_first(
      nodes[[k]],
      paste0(
        "./div[contains(@class, 'gt_column_spanner') or",
        " (parent::th and contains(@style, 'border-bottom')) or",
        " (contains(@style, 'border-') and not(../*[2]))]"
      )
    )
    if (!is.na(box)) {
      spanner[[k]] <- .css_look(
        .css_parse(xml2::xml_attr(box, "style")),
        looks[[look[[k]]]]
      )
    }
    text[[k]] <- .html_pieces(
      nodes[[k]],
      looks[[look[[k]]]],
      styles,
      room[[j[[k]]]]
    )
  }

  # Titles and notes are drawn apart from the table, so a line that two of
  # them share, or one shares with the table, is drawn by one side only.
  title_rows <- which(is_title(sections$thead))
  edges$at[i %in% title_rows[-1L] | i > start[[3L]], "top"] <- NA
  edges$at[i %in% max(title_rows, 0L), "bottom"] <- NA
  style <- .cell_styles(looks, look, edges, spanner, root, styles)

  head_rows <- setdiff(seq_len(size[["thead"]]), title_rows)
  grid <- function(rows) .cell_grid(rows, nc, i, j, rs, cs, text, style)
  lines <- function(rows) {
    at <- which(i %in% rows)
    if (length(at) > 0L) list(text = text[at], style = style[at])
  }
  body_rows <- start[[2L]] + seq_len(size[["tbody"]])
  body <- .decimal_columns(grid(body_rows), styles)
  group <- is_group(sections$tbody)
  titles <- lines(title_rows)
  caption <- xml2::xml_find_first(table, "./caption")
  if (!is.na(caption)) {
    look <- .css_look(
      .tag_css("caption", .css_parse(xml2::xml_attr(caption, "style"))),
      root
    )
    titles <- list(
      text = c(list(.html_pieces(caption, look, styles)), titles$text),
      style = c(styles$id(.look_columns(look, NULL, root)), titles$style)
    )
  }
  list(
    body = body,
    header = if (length(head_rows) > 0L) grid(head_rows),
    titles = titles,
    footnotes = lines(start[[3L]] + seq_len(size[["tfoot"]])),
    styles = styles$table(),
    keep = if (any(group)) group & seq_along(group) < length(group),
    font_family = root$font_family,
    font_size = root$font_size
  )
}

# The width of each column inside its padding, in points: what `<col>` says,
# or about the width of the longest text. A bar in percent is measured by it.
.column_room <- function(table, nc, j, cs, text, looks, look) {
  size <- vapply(looks, `[[`, 0, "font_size")[look]
  wide <- nchar(trimws(gsub("\\s+", " ", text))) * size / 2
  one <- cs == 1L
  out <- vapply(seq_len(nc), \(c) max(0, wide[one & j == c]), 0)
  col <- xml2::xml_find_all(table, "./col | ./colgroup/col")
  if (length(col) == nc) {
    said <- vapply(
      xml2::xml_attr(col, "style"),
      \(s) {
        width <- .css_parse(s)["width"]
        if (is.na(width) || endsWith(width, "%")) NA else .css_length(width)
      },
      0
    )
    pad <- vapply(
      looks,
      \(l) sum(l$padding_left, l$padding_right),
      0
    )[look]
    pad <- vapply(seq_len(nc), \(c) max(0, pad[one & j == c]), 0)
    out <- ifelse(is.na(said), out, said - pad)
  }
  # A column of bars alone has no text to go by.
  ifelse(out > 0, out, 72)
}

# Build the table from what .read_html_table() returned. `width` is the CSS
# width of the table; `inside` the width between the margins, in inches.
.finish <- function(args, table, width, inside = NULL) {
  if (!is.null(the$orientation)) {
    inside <- NULL
  }
  .fit(args, \(args) .lay_out(args, table, width, inside))
}

.lay_out <- function(args, table, width, inside) {
  share <- args$styles$indent_share
  args$styles$indent_share <- NULL
  spec <- do.call(tabular::new_tabular, args)
  col <- xml2::xml_find_all(table, "./col | ./colgroup/col")
  cols <- vapply(
    xml2::xml_attr(col, "style"),
    \(s) {
      css <- .css_parse(s)
      if ("width" %in% names(css)) css[["width"]] else NA_character_
    },
    "",
    USE.NAMES = FALSE
  )
  inside <- inside %||% .inside(spec@preset)
  whole <- .css_length(width, inside * 72)
  if (!all(is.na(cols))) {
    if (is.na(whole)) {
      whole <- inside * 72
    }
    args$width <- vapply(
      cols,
      \(w) if (is.na(w)) NA_real_ else .css_length(w, whole) / 72,
      0,
      USE.NAMES = FALSE
    )
    spec <- do.call(tabular::new_tabular, args)
  } else if (!is.na(whole) && !identical(width, "100%")) {
    # The columns share the width as their contents do.
    own <- .column_widths(spec)
    args$width <- own * whole / 72 / sum(own)
    spec <- do.call(tabular::new_tabular, args)
  }
  window <- function(spec) {
    if (!identical(width, "100%")) {
      return(spec)
    }
    tabular::preset(spec, width_mode = "window")
  }
  spec <- window(spec)
  if (!all(is.na(share))) {
    args <- .share_indents(args, share, .column_widths(spec))
    spec <- window(do.call(tabular::new_tabular, args))
  }
  spec
}

# In inches.
.column_widths <- function(spec) {
  cols <- tabular::as_grid(spec)@metadata$cols
  vapply(cols, \(col) as.numeric(col@width), 0, USE.NAMES = FALSE)
}

# Turn indents that are a share of the column width into padding. A look that
# stands in several columns becomes one look for each.
.share_indents <- function(args, share, width) {
  for (part in c("body", "header", "titles", "footnotes")) {
    style <- args[[part]]$style
    # A title or note is as wide as the table.
    wide <- if (is.matrix(style)) width else sum(width)
    at <- which(!is.na(share[style]))
    if (length(at) == 0L) {
      next
    }
    column <- if (is.matrix(style)) col(style)[at] else rep(1L, length(at))
    old <- style[at]
    key <- paste(old, column)
    first <- !duplicated(key)
    twins <- args$styles[old[first], , drop = FALSE]
    twins$padding_left <- twins$padding_left +
      share[old[first]] * wide[column[first]] * 72
    args[[part]]$style[at] <- nrow(args$styles) + match(key, key[first])
    args$styles <- rbind(args$styles, twins)
  }
  args
}

# The width between the margins of the page a table will be printed on.
.inside <- function(page) {
  paper <- list(letter = c(8.5, 11), a4 = c(8.27, 11.69))[[page@paper_size]]
  side <- if (page@orientation == "landscape") paper[[2L]] else paper[[1L]]
  side - sum(rep_len(page@margins, 4L)[c(2L, 4L)])
}

# The four edges of every cell after neighbours have agreed on one line:
# `hidden` wins, then the wider, then the style, then the cell over its row,
# section and table, then the one further up or left (CSS 2.1, 17.6.2.1).
.collapse_borders <- function(
  nr,
  nc,
  i,
  j,
  rs,
  cs,
  look,
  looks,
  row_looks,
  section_look,
  start,
  root
) {
  lines <- list()
  across <- matrix(0, nr + 1L, nc)
  down <- matrix(0, nr, nc + 1L)
  across_id <- matrix(NA_integer_, nr + 1L, nc)
  down_id <- matrix(NA_integer_, nr, nc + 1L)
  rank <- function(b, level) {
    if (is.null(b)) {
      0
    } else if (b$style == "hidden") {
      Inf
    } else {
      b$width * 1e4 + .border_rank[[b$style]] * 10 + level
    }
  }
  # Offer one border to a set of edges.
  offer <- function(b, level, at, side) {
    r <- rank(b, level)
    if (r == 0) {
      return()
    }
    n <- length(lines) + 1L
    lines[[n]] <<- b
    if (side %in% c("top", "bottom")) {
      win <- r > across[at]
      across[at[win, , drop = FALSE]] <<- r
      across_id[at[win, , drop = FALSE]] <<- n
    } else {
      win <- r > down[at]
      down[at[win, , drop = FALSE]] <<- r
      down_id[at[win, , drop = FALSE]] <<- n
    }
  }
  box <- function(b, level, r1, r2) {
    cols <- seq_len(nc)
    rows <- seq.int(r1, r2)
    offer(b$bottom, level, cbind(r2 + 1L, cols), "bottom")
    offer(b$top, level, cbind(r1, cols), "top")
    offer(b$right, level, cbind(rows, nc + 1L), "right")
    offer(b$left, level, cbind(rows, 1L), "left")
  }

  for (side in c("bottom", "top", "right", "left")) {
    for (l in seq_along(looks)) {
      b <- looks[[l]]$border[[side]]
      if (is.null(b)) {
        next
      }
      at <- which(look == l)
      long <- if (side %in% c("bottom", "top")) cs[at] else rs[at]
      step <- sequence(long) - 1L
      row <- rep.int(i[at], long)
      col <- rep.int(j[at], long)
      edge <- switch(
        side,
        bottom = cbind(row + rep.int(rs[at], long), col + step),
        top = cbind(row, col + step),
        right = cbind(row + step, col + rep.int(cs[at], long)),
        left = cbind(row + step, col)
      )
      offer(b, 4, edge, side)
    }
  }
  for (r in seq_len(nr)) {
    if (length(row_looks[[r]]$border) > 0L) {
      box(row_looks[[r]]$border, 3, r, r)
    }
  }
  for (s in seq_along(section_look)) {
    if (start[[s + 1L]] > start[[s]]) {
      box(section_look[[s]]$border, 2, start[[s]] + 1L, start[[s + 1L]])
    }
  }
  box(root$border, 1, 1L, nr)
  hidden <- which(vapply(
    lines,
    \(b) b$style == "hidden" || is.na(b$color),
    NA
  ))
  across_id[across_id %in% hidden] <- NA
  down_id[down_id %in% hidden] <- NA

  list(
    lines = lines,
    at = cbind(
      top = across_id[cbind(i, j)],
      right = down_id[cbind(i, j + cs)],
      bottom = across_id[cbind(i + rs, j)],
      left = down_id[cbind(i, j)]
    )
  )
}

# A row number of the style table for every cell.
.cell_styles <- function(looks, look, edges, spanner, root, styles) {
  special <- !vapply(spanner, is.null, NA)
  key <- paste(
    look,
    edges$at[, 1L],
    edges$at[, 2L],
    edges$at[, 3L],
    edges$at[, 4L]
  )
  key[special] <- paste(key[special], which(special))
  first <- which(!duplicated(key))
  ids <- vapply(
    first,
    \(k) {
      box <- spanner[[k]]
      out <- .look_columns(looks[[look[[k]]]], box, root)
      for (side in .sides) {
        line <- edges$at[k, side]
        line <- if (is.na(line)) NULL else edges$lines[[line]]
        own <- box$border[[side]]
        if (!is.null(own) && !is.na(own$color)) {
          line <- own
        }
        out <- c(out, .border_columns(line, side))
      }
      styles$id(out)
    },
    1L
  )
  ids[match(key, key[first])]
}

# A look as columns of the style table, without its borders. `box` is the
# look of a box inside the cell that adds its own padding.
.look_columns <- function(l, box, root) {
  pad <- function(side) {
    sum(l[[paste0("padding_", side)]], box[[paste0("padding_", side)]])
  }
  list(
    # Always said, because tabular sets header text in bold by itself.
    bold = l$bold,
    italic = if (l$italic) TRUE,
    underline = if (l$underline) TRUE,
    strike = if (l$strike) TRUE,
    color = l$color,
    background = if (!identical(l$under, "#FFFFFF")) l$under,
    font_family = if (!identical(l$font_family, root$font_family)) {
      l$font_family[[1L]]
    },
    font_size = round(l$font_size, 2),
    align = l$align,
    valign = if (isTRUE(l$valign %in% c("top", "middle", "bottom"))) {
      l$valign
    },
    wrap = if (!l$wrap) FALSE,
    line_height = l$line_height,
    rotate = l$rotate,
    row_height = l$row_height,
    padding_top = pad("top"),
    padding_right = pad("right"),
    padding_bottom = pad("bottom"),
    padding_left = pad("left") + max(l$indent, 0),
    indent_share = if (isTRUE(l$indent_share > 0)) l$indent_share
  )
}

.border_columns <- function(line, side) {
  if (is.null(line)) {
    return(NULL)
  }
  style <- line$style
  if (!style %in% c("solid", "dashed", "dotted", "double")) {
    .lose(
      "approximated",
      paste0("a border of style ", style, ", saved as solid")
    )
    style <- "solid"
  }
  # CSS counts both lines and the gap of a double border; brdr() counts one.
  width <- if (style == "double") line$width / 3 else line$width
  stats::setNames(
    list(style, round(width, 3), line$color),
    paste0("border_", side, c("_style", "_width", "_color"))
  )
}

# The cells of some rows as the `body` or `header` of new_tabular().
.cell_grid <- function(rows, nc, i, j, rs, cs, text, style) {
  n <- length(rows)
  out <- list(
    text = matrix(list(""), n, nc),
    style = matrix(NA_integer_, n, nc),
    merge = matrix(NA_integer_, n, nc)
  )
  at <- which(i %in% rows)
  row <- match(i[at], rows)
  spot <- cbind(row, j[at])
  out$text[spot] <- text[at]
  out$style[spot] <- style[at]
  for (k in which(rs[at] > 1L | cs[at] > 1L)) {
    c <- at[[k]]
    r <- seq.int(row[[k]], min(n, row[[k]] + rs[[c]] - 1L))
    s <- seq.int(j[[c]], j[[c]] + cs[[c]] - 1L)
    out$merge[r, s] <- k
    out$style[r, s] <- style[[c]]
  }
  out
}

# gt pads numbers with figure spaces so that decimal marks line up. Take the
# padding out and let tabular align the column by its marks.
.decimal_columns <- function(body, styles) {
  pad <- "\u2007"
  for (c in seq_len(ncol(body$text))) {
    cells <- vapply(
      body$text[, c],
      \(x) if (is.character(x)) x else NA_character_,
      ""
    )
    if (!any(startsWith(cells, pad) | endsWith(cells, pad), na.rm = TRUE)) {
      next
    }
    clean <- gsub(paste0("^", pad, "+|", pad, "+$"), "", cells)
    number <- !is.na(clean) & grepl("[0-9]", clean) & is.na(body$merge[, c])
    body$text[number, c] <- clean[number]
    body$style[number, c] <- vapply(
      body$style[number, c],
      \(s) styles$with(s, "decimal", TRUE),
      1L
    )
  }
  body
}
