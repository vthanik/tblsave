# html_text.R: the text of an HTML element as the pieces `new_tabular()` takes.

.block_tags <- c(
  "p",
  "div",
  "ul",
  "ol",
  "li",
  "h1",
  "h2",
  "h3",
  "h4",
  "h5",
  "h6",
  "blockquote",
  "pre",
  "table",
  "tr"
)

.run_props <- c("bold", "italic", "underline", "strike", "color", "font_size")

# `node` is a cell with elements inside; `look` its own look. A plain
# string comes back when nothing in it differs from the cell.
# `room` is the width in points that 100% stands for.
.html_pieces <- function(node, look, styles, room = 72) {
  pieces <- list()
  add <- function(text, at, script, link) {
    if (isTRUE(at$small_caps)) {
      # Capitals for all, those of small letters at 80 % of the size.
      small <- at
      small$small_caps <- at$small_caps <- FALSE
      small$font_size <- 0.8 * at$font_size
      parts <- regmatches(text, gregexpr("[[:lower:]]+|[^[:lower:]]+", text))
      for (part in parts[[1L]]) {
        low <- grepl("^[[:lower:]]", part)
        add(toupper(part), if (low) small else at, script, link)
      }
      return()
    }
    pieces[[length(pieces) + 1L]] <<- list(
      text = text,
      look = at,
      script = script,
      link = link
    )
  }
  edge <- function(side, need = "") {
    pieces[[length(pieces) + 1L]] <<- list(edge = side, need = need)
  }
  # `row` is TRUE for the children of a flex box, which stand side by side.
  walk <- function(node, at, script, link, row = FALSE) {
    start <- length(pieces)
    for (child in xml2::xml_contents(node)) {
      type <- xml2::xml_type(child)
      if (type %in% c("text", "cdata")) {
        text <- .css_case(xml2::xml_text(child), at$transform)
        if (.is_hidden(at)) {
          text <- .blank(text, look$align)
          pieces[[length(pieces) + 1L]] <<- list(
            text = text,
            look = look,
            blank = TRUE
          )
          next
        }
        add(
          if (isTRUE(at$pre)) text else gsub("[ \t\r\n\f]+", " ", text),
          at,
          script,
          link
        )
        next
      }
      tag <- if (type == "element") xml2::xml_name(child) else "comment"
      if (tag %in% c("comment", "script", "style", "title", "template")) {
        next
      }
      # KaTeX puts a drawing of the formula beside the formula itself.
      if (grepl("\\bkatex-html\\b", xml2::xml_attr(child, "class"))) {
        next
      }
      if (tag == "math") {
        .lose("approximated", "a formula, written on one line")
        line <- .parse_html(paste0("<p>", .math_html(child), "</p>"))
        walk(xml2::xml_find_first(line, "//p"), at, script, link)
        next
      }
      if (tag == "br") {
        add("\n", at, NULL, NULL)
        next
      }
      css <- .css_parse(xml2::xml_attr(child, "style"))
      if (identical(unname(css["display"]), "none")) {
        next
      }
      if (tag %in% c("img", "svg")) {
        image <- .html_image(child, tag, at)
        if (!is.null(image)) {
          pieces[[length(pieces) + 1L]] <<- image
        }
        next
      }
      if (
        tag %in%
          c(
            "input",
            "button",
            "select",
            "textarea",
            "video",
            "audio",
            "iframe",
            "canvas",
            "object"
          )
      ) {
        .lose("dropped", paste0("a web page part, <", tag, ">"))
        next
      }
      # Without an address it is not a link and looks like any text.
      if (tag == "a" && is.na(xml2::xml_attr(child, "href"))) {
        tag <- "span"
      }
      hover <- xml2::xml_attr(child, "title")
      if (!hover %in% c(NA, "", trimws(xml2::xml_text(child)))) {
        .lose("dropped", "text that shows under the mouse pointer")
      }
      float <- tolower(css["float"]) %in% c("left", "right")
      place <- .css_place(tag, css, row || float)
      before <- length(pieces)
      box <- .html_box(child, css, at, look, room)
      if (!is.null(box)) {
        if (place == "block") {
          add("\r", at, NULL, NULL)
        }
        pieces[[length(pieces) + 1L]] <<- box
        add(if (place == "block") "\r" else " ", at, NULL, NULL)
        if (identical(unname(css["float"]), "left")) {
          pieces <<- .to_front(pieces, start, before)
        }
        next
      }
      pair <- .stacked(child, css)
      if (!is.null(pair)) {
        add(pair[[1L]], at, "super", link)
        add(pair[[2L]], at, "sub", link)
        next
      }
      inside <- .css_look(.tag_css(tag, css), at)
      raise <- if ("vertical-align" %in% names(css)) {
        .css_raise(css[["vertical-align"]])
      }
      mark <- switch(tag, sup = "super", sub = "sub", raise %||% script)
      to <- if (tag == "a") {
        .safe_link(xml2::xml_attr(child, "href"))
      } else {
        link
      }
      block <- place == "block"
      if (block) {
        add("\r", at, NULL, NULL)
      } else if (place == "box") {
        if (row && before > start) {
          add(" ", at, NULL, NULL)
        }
        edge("in")
      }
      if (tag == "li") {
        ordered <- identical(xml2::xml_name(xml2::xml_parent(child)), "ol")
        n <- length(xml2::xml_find_all(child, "preceding-sibling::li")) + 1L
        # Browsers push a list to the right by about five spaces a level.
        level <- length(xml2::xml_find_all(
          child,
          "ancestor::ul|ancestor::ol"
        ))
        bullet <- if (ordered) paste0(n, ".") else "\u2022"
        add(
          paste0(strrep("\u00a0", 5L * level), bullet, " "),
          inside,
          NULL,
          NULL
        )
      }
      walk(child, inside, mark, to, .is_flex_row(css))
      if (block) {
        add("\r", at, NULL, NULL)
      } else if (place == "box") {
        edge("out", css)
        if (float) {
          add(" ", at, NULL, NULL)
        }
        if (identical(unname(css["float"]), "left")) {
          pieces <<- .to_front(pieces, start, before)
        }
      }
    }
  }
  walk(node, look, NULL, NULL)
  .finish_pieces(pieces, look, styles)
}

# A MathML element as one line of HTML: a fraction as a/b, a root with its
# sign, limits and exponents lowered and raised.
.math_html <- function(node) {
  tag <- xml2::xml_name(node)
  text <- trimws(gsub("[\u2061-\u2064]", "", xml2::xml_text(node)))
  safe <- gsub(
    "<",
    "&lt;",
    gsub("&", "&amp;", text, fixed = TRUE),
    fixed = TRUE
  )
  if (tag == "mi") {
    plain <- nchar(text) != 1L ||
      identical(xml2::xml_attr(node, "mathvariant"), "normal")
    return(if (plain) safe else paste0("<i>", safe, "</i>"))
  }
  if (tag %in% c("mn", "mo", "mtext", "ms")) {
    return(safe)
  }
  parts <- xml2::xml_children(node)
  parts <- parts[!grepl("^annotation", xml2::xml_name(parts))]
  html <- vapply(as.list(parts), .math_html, "")
  # Whatever has more than one term needs brackets under a line or a root.
  whole <- \(x) {
    if (grepl("[ /]", gsub("<[^>]*>", "", x))) paste0("(", x, ")") else x
  }
  low <- \(x) paste0("<sub>", x, "</sub>")
  high <- \(x) paste0("<sup>", x, "</sup>")
  if (tag == "mover" && isTRUE(html[[2L]] %in% names(.math_accents))) {
    # The mark goes onto the last letter, inside its tag.
    mark <- paste0("\\1", .math_accents[[html[[2L]]]], "\\2")
    return(sub("([^<>])((</[a-z]+>)*)$", mark, html[[1L]]))
  }
  switch(
    tag,
    mfrac = paste0(" ", whole(html[[1L]]), "/", whole(html[[2L]]), " "),
    msqrt = paste0(" \u221a", whole(.math_row(parts, html)), " "),
    mroot = paste0(" ", high(html[[2L]]), "\u221a", whole(html[[1L]]), " "),
    msub = ,
    munder = paste0(html[[1L]], low(html[[2L]])),
    msup = ,
    mover = paste0(html[[1L]], high(html[[2L]])),
    msubsup = ,
    munderover = paste0(html[[1L]], low(html[[2L]]), high(html[[3L]])),
    mtr = paste(html, collapse = ", "),
    mtable = paste(html, collapse = "; "),
    mspace = " ",
    .math_row(parts, html)
  )
}

.math_accents <- c(
  "\u02c9" = "\u0304",
  "\u00af" = "\u0304",
  "^" = "\u0302",
  "\u02c6" = "\u0302",
  "~" = "\u0303",
  "\u02dc" = "\u0303",
  "\u02d9" = "\u0307",
  "\u00a8" = "\u0308",
  "\u20d7" = "\u20d7"
)

# Terms side by side, with a space around an operator between two of them and
# around a sum. A minus in front of a term stays with it.
.math_row <- function(parts, html) {
  text <- trimws(xml2::xml_text(parts))
  sign <- xml2::xml_name(parts) == "mo" &
    grepl(
      "^[-+=<>~\u00b1\u00b7\u00d7\u2190-\u21ff\u2208-\u220d\u2212\u2213\u2217\u2223-\u222a\u223c-\u22ff]$",
      text
    )
  open <- c(
    TRUE,
    sign[-length(sign)] | grepl("^[(\\[{|,]$", text[-length(text)])
  )
  between <- sign & !open[seq_along(sign)]
  sum <- grepl("^[\u220f-\u2211\u222b-\u2233]", text)
  spaced <- between | sum
  html[spaced] <- paste0(" ", html[spaced], " ")
  trimws(gsub(" +", " ", paste(html, collapse = "")))
}

.is_hidden <- function(look) isTRUE(look$clear) || isTRUE(look$hidden)

# Room for text that is not to be seen. A figure space is as wide as a digit,
# and beside a number it leads to decimal alignment.
.blank <- function(text, align) {
  text <- gsub("[ \t\r\n\f]+", "", text)
  if (identical(align, "right")) {
    strrep("\u2007", nchar(text))
  } else {
    strrep("\u00a0", 2L * nchar(text))
  }
}

# Two small numbers above each other, as the two of an isotope, or NULL.
.stacked <- function(node, css) {
  parts <- xml2::xml_contents(node)
  if (
    identical(unname(css["display"]), "inline-block") &&
      "vertical-align" %in% names(css) &&
      identical(.css_raise(css[["vertical-align"]]), "sub") &&
      identical(xml2::xml_name(parts), c("text", "br", "text"))
  ) {
    trimws(xml2::xml_text(parts[c(1L, 3L)]))
  }
}

.is_flex_row <- function(css) {
  tolower(css["display"]) %in%
    c("flex", "inline-flex") &&
    !any(grepl(
      "column",
      css[names(css) %in% c("flex-direction", "flex-flow")]
    ))
}

# How an element stands in its line: a "block" of its own, a "box" in the
# line, or "text".
.css_place <- function(tag, css, beside) {
  display <- tolower(css["display"])
  if (beside || grepl("^inline-", display)) {
    "box"
  } else if (display %in% c("inline", "contents")) {
    "text"
  } else if (!is.na(display) || tag %in% .block_tags) {
    "block"
  } else {
    "text"
  }
}

# Move what came after `before` to the front of the line it floats in, which
# began after `start` or after the last block.
.to_front <- function(pieces, start, before) {
  if (before <= start) {
    return(pieces)
  }
  old <- seq.int(start + 1L, before)
  ends <- vapply(pieces[old], \(p) identical(p$text, "\r"), NA)
  at <- max(start, old[ends])
  new <- seq.int(before + 1L, length.out = length(pieces) - before)
  c(
    pieces[seq_len(at)],
    pieces[new],
    pieces[seq.int(at + 1L, length.out = before - at)]
  )
}

# An element that shows by its background alone, as a picture: a box with a
# size and no text, or a bar whose length is a percentage, with its label.
.html_box <- function(node, css, at, look, room) {
  if (!all(c("background-color", "height", "width") %in% names(css))) {
    return(NULL)
  }
  color <- .css_color(css[["background-color"]])
  height <- .css_length(css[["height"]], at$font_size)
  text <- trimws(gsub("\\s+", " ", xml2::xml_text(node)))
  bar <- endsWith(css[["width"]], "%")
  if (
    is.null(color) ||
      !isTRUE(height > 0) ||
      endsWith(css[["height"]], "%") ||
      (!bar && nzchar(text)) ||
      !is.na(xml2::xml_find_first(node, ".//svg | .//img"))
  ) {
    return(NULL)
  }
  width <- .css_length(css[["width"]], if (bar) room else at$font_size)
  whole <- if (bar) max(room, width) else width
  track <- if (bar && !identical(at$under, look$under)) at$under
  if (!isTRUE(whole > 0) || (color[[4L]] == 0 && is.null(track))) {
    return(NULL)
  }
  if (!rlang::is_installed("rsvg")) {
    .lose("dropped", "a coloured box; install the rsvg package to keep it")
    return(NULL)
  }
  fill <- .css_flatten(color, at$under)
  corner <- css[grepl("^border-.*radius$", names(css))]
  corner <- if (length(corner) > 0L) {
    .css_length(.css_words(corner[[1L]])[[1L]], min(width, height))
  }
  rect <- function(width, fill, corner = 0) {
    sprintf(
      "<rect width='%s' height='%s' rx='%s' fill='%s'/>",
      width,
      height,
      if (isTRUE(corner > 0)) min(corner, height / 2, width / 2) else 0,
      fill
    )
  }
  svg <- paste0(
    sprintf(
      "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 %s %s'>",
      whole,
      height
    ),
    if (!is.null(track)) rect(whole, track),
    if (width > 0 && !is.na(fill)) rect(width, fill, corner),
    if (nzchar(text)) .bar_label(node, css, at, text, width, height),
    "</svg>"
  )
  .lose("approximated", "a coloured box, saved as a 300 dpi picture")
  out <- list(
    image = rsvg::rsvg_png(
      charToRaw(enc2utf8(svg)),
      width = ceiling(whole * 300 / 72)
    ),
    width = whole / 72,
    height = height / 72
  )
  if (nzchar(text)) {
    out$alt <- text
  }
  out
}

# The label in or beside a bar, as SVG.
.bar_label <- function(node, css, at, text, width, height) {
  look <- .css_look(css, at)
  inner <- xml2::xml_find_first(node, "./*")
  own <- character()
  if (!is.na(inner)) {
    own <- .css_parse(xml2::xml_attr(inner, "style"))
    look <- .css_look(.tag_css(xml2::xml_name(inner), own), look)
  }
  if (.is_hidden(look)) {
    return("")
  }
  move <- vapply(
    c("left", "margin-left", "padding-left"),
    \(name) {
      if (name %in% names(own)) .css_length(own[[name]], width) else NA_real_
    },
    0
  )
  # Without a place of its own it stands where the bar puts its content.
  end <- c(css, own)[c("justify-content", "text-align")]
  end <- if (any(!is.na(move))) "" else end[!is.na(end)]
  anchor <- if (any(end %in% c("flex-end", "end", "right"))) {
    "end"
  } else if ("center" %in% end) {
    "middle"
  } else {
    "start"
  }
  sprintf(
    paste0(
      "<text x='%s' y='%s' text-anchor='%s' fill='%s' font-size='%s'",
      " font-weight='%s' font-family='%s'>%s</text>"
    ),
    sum(
      move,
      switch(anchor, end = width, middle = width / 2, 0),
      na.rm = TRUE
    ),
    # Capitals and digits are about 0.72 of the font size high.
    height / 2 + 0.36 * look$font_size,
    anchor,
    look$color,
    look$font_size,
    if (look$bold) "bold" else "normal",
    paste(look$font_family, collapse = ", "),
    .xml_text(text)
  )
}

.xml_text <- function(x) {
  gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE)
}

# The styles that a browser gives a tag by itself, under its own `css`.
.tag_css <- function(tag, css) {
  out <- switch(
    tag,
    b = ,
    strong = c("font-weight" = "bold"),
    caption = c("text-align" = "center"),
    th = c("font-weight" = "bold", "text-align" = "center"),
    i = ,
    em = ,
    cite = ,
    var = c("font-style" = "italic"),
    u = ,
    ins = c("text-decoration" = "underline"),
    a = c("text-decoration" = "underline", "color" = "#0000EE"),
    s = ,
    strike = ,
    del = c("text-decoration" = "line-through"),
    code = ,
    kbd = ,
    samp = ,
    pre = c("font-family" = "monospace"),
    small = c("font-size" = "smaller"),
    big = c("font-size" = "larger"),
    mark = c("background-color" = "#FFFF00"),
    h1 = c("font-size" = "2em", "font-weight" = "bold"),
    h2 = c("font-size" = "1.5em", "font-weight" = "bold"),
    h3 = c("font-size" = "1.17em", "font-weight" = "bold"),
    h4 = ,
    h5 = ,
    h6 = c("font-weight" = "bold"),
    character()
  )
  out[names(css)] <- css
  out
}

.css_raise <- function(x) {
  x <- tolower(x)
  size <- .css_length(x)
  if (x %in% c("super", "text-top") || isTRUE(size > 0)) {
    "super"
  } else if (x %in% c("sub", "text-bottom") || isTRUE(size < 0)) {
    "sub"
  }
}

.css_case <- function(text, transform) {
  switch(
    transform %||% "none",
    uppercase = toupper(text),
    lowercase = tolower(text),
    capitalize = gsub(
      "(^|[^[:alnum:]'])([[:lower:]])",
      "\\1\\U\\2",
      text,
      perl = TRUE
    ),
    text
  )
}

# Web and mail addresses, and places in the file. Anything else is text.
.safe_link <- function(href) {
  if (grepl("^(https?://|mailto:|#.)", href, ignore.case = TRUE)) {
    return(href)
  }
  .lose("dropped", paste0("the link target `", substr(href, 1L, 60L), "`"))
  NULL
}

# Lay out white space as a browser does, then name the style of each piece.
.finish_pieces <- function(pieces, look, styles) {
  out <- list()
  at_start <- TRUE
  wanted <- FALSE
  # The open boxes: where each began, and if that was at the start of a line.
  opened <- integer()
  was <- logical()
  for (piece in pieces) {
    if (!is.null(piece$edge)) {
      # White space at either end of a box in the line does not print.
      if (piece$edge == "in") {
        opened <- c(opened, length(out))
        was <- c(was, at_start)
        at_start <- TRUE
        next
      }
      from <- opened[[length(opened)]]
      opened <- opened[-length(opened)]
      before <- was[[length(was)]]
      was <- was[-length(was)]
      out <- .close_box(out, from, piece$need)
      at_start <- length(out) == from && before
      next
    }
    if (is.null(piece$text)) {
      if (wanted) {
        out[[length(out) + 1L]] <- list(text = "\n")
        wanted <- FALSE
      }
      out[[length(out) + 1L]] <- piece
      at_start <- FALSE
      next
    }
    if (piece$text == "\r") {
      # The edge of a block: a new line, but only between two texts.
      wanted <- wanted || length(out) > 0L
      at_start <- TRUE
      next
    }
    pre <- isTRUE(piece$look$pre)
    if (at_start && !pre) {
      piece$text <- sub("^ +", "", piece$text)
    }
    if (!nzchar(piece$text)) {
      next
    }
    if (wanted) {
      out[[length(out) + 1L]] <- list(text = "\n")
      wanted <- FALSE
    }
    at_start <- !pre && grepl("[ \n]$", piece$text)
    entry <- list(text = piece$text)
    same <- vapply(
      .run_props,
      \(p) identical(piece$look[[p]], look[[p]]),
      NA
    )
    own <- piece$look[.run_props[!same]]
    if (!identical(piece$look$font_family, look$font_family)) {
      own$font_family <- piece$look$font_family[[1L]]
    }
    if (!identical(piece$look$under, look$under)) {
      own$highlight <- piece$look$under
    }
    if (!is.null(piece$script)) {
      # A raised or lowered text is made smaller by its script already.
      own$font_size <- NULL
      entry$script <- piece$script
    }
    entry$link <- piece$link
    if (!is.null(piece$link) && !isTRUE(piece$look$underline)) {
      own$underline <- FALSE
    }
    if (length(own) > 0L) {
      entry$style <- styles$id(own)
    }
    out[[length(out) + 1L]] <- entry
  }
  words <- unlist(lapply(out, `[[`, "text"))
  if (
    length(words) > 0L &&
      length(words) == length(out) &&
      any(grepl("[\u2007\u00a0]", words)) &&
      !any(grepl("[^\u2007\u00a0 \n]", words)) &&
      any(vapply(pieces, \(p) isTRUE(p$blank), NA))
  ) {
    return("")
  }
  # White space at the end of a cell does not print.
  while (length(out) > 0L && !is.null(out[[length(out)]]$text)) {
    last <- length(out)
    text <- sub("[ \n]+$", "", out[[last]]$text)
    out[[last]]$text <- text
    if (nzchar(text)) {
      break
    }
    out[[last]] <- NULL
  }
  if (length(out) == 0L) {
    return("")
  }
  plain <- vapply(out, \(p) identical(names(p), "text"), NA)
  if (all(plain)) {
    return(paste(vapply(out, `[[`, "", "text"), collapse = ""))
  }
  out
}

# Trim the end of a box in the line, whose pieces came after `from`, and fill
# it up to a width in `ch`, the width of a digit.
.close_box <- function(out, from, css) {
  last <- length(out)
  if (last > from && !is.null(out[[last]]$text)) {
    out[[last]]$text <- sub(" +$", "", out[[last]]$text)
    if (!nzchar(out[[last]]$text)) {
      out[[last]] <- NULL
    }
  }
  width <- css["width"]
  if (is.na(width) || !grepl("^[0-9]+ch$", width)) {
    return(out)
  }
  inside <- out[seq.int(from + 1L, length.out = length(out) - from)]
  words <- unlist(lapply(inside, `[[`, "text"))
  free <- as.integer(sub("ch", "", width)) - sum(nchar(words))
  if (length(words) < length(inside) || free < 1L) {
    return(out)
  }
  fill <- list(list(text = strrep("\u2007", free)))
  right <- css["text-align"] %in% c("right", "end")
  append(out, fill, if (right) from else length(out))
}

# A picture held in the page itself. Nothing is ever downloaded.
.html_image <- function(node, tag, look) {
  alt <- xml2::xml_attr(node, "alt")
  css <- .css_parse(xml2::xml_attr(node, "style"))
  size <- function(side) {
    value <- if (side %in% names(css)) {
      css[[side]]
    } else {
      xml2::xml_attr(node, side)
    }
    if (is.na(value) || grepl("%$", value)) {
      return(NULL)
    }
    if (grepl("^[0-9.]+$", value)) {
      value <- paste0(value, "px")
    }
    points <- .css_length(value, look$font_size)
    if (is.na(points)) NULL else points / 72
  }
  out <- list(width = size("width"), height = size("height"))
  if (!is.na(alt) && nzchar(alt)) {
    out$alt <- alt
  }
  source <- if (tag == "svg") "svg" else xml2::xml_attr(node, "src")
  bytes <- NULL
  if (tag == "svg") {
    # `currentColor` in the drawing is the colour of the text around it.
    if (is.na(xml2::xml_attr(node, "color"))) {
      xml2::xml_set_attr(node, "color", look$color)
    }
    svg <- as.character(node)
    if (!grepl("^<svg[^>]* xmlns=", svg)) {
      svg <- sub("<svg", "<svg xmlns=\"http://www.w3.org/2000/svg\"", svg)
    }
  } else if (grepl("^data:image/svg\\+xml;base64,", source)) {
    svg <- rawToChar(.base64(source))
  } else if (grepl("^data:image/(png|jpe?g);base64,", source)) {
    svg <- NULL
    bytes <- .base64(source)
  } else {
    where <- if (startsWith(source, "data:")) {
      sub("[;,].*", "", source)
    } else {
      paste0("`", substr(source, 1L, 60L), "`, which is not inside the table")
    }
    .lose("dropped", paste("an image,", where))
    return(NULL)
  }
  if (!is.null(svg)) {
    if (!rlang::is_installed("rsvg")) {
      .lose("dropped", "an SVG image; install the rsvg package to keep it")
      return(NULL)
    }
    svg <- .svg_names(svg)
    pixels <- if (is.null(out$height)) 600 else out$height * 300
    bytes <- tryCatch(
      rsvg::rsvg_png(charToRaw(enc2utf8(svg)), height = pixels),
      error = \(e) NULL
    )
    if (is.null(bytes)) {
      .lose("dropped", "an SVG image that cannot be drawn")
      return(NULL)
    }
    .lose("approximated", "an SVG image, saved as a 300 dpi picture")
  }
  c(list(image = bytes), Filter(Negate(is.null), out))
}

# An HTML parser writes all names in lower case; SVG needs these as they are.
# They are the ones for still pictures from the "adjust SVG" tables of the HTML
# standard, section 13.2.6.
.svg_names <- function(svg) {
  names <- strsplit(
    paste(
      "attributeName baseFrequency calcMode clipPath clipPathUnits diffuseConstant",
      "edgeMode feBlend feColorMatrix feComponentTransfer feComposite",
      "feConvolveMatrix feDiffuseLighting feDisplacementMap feDistantLight",
      "feDropShadow feFlood feFuncA feFuncB feFuncG feFuncR feGaussianBlur",
      "feImage feMerge feMergeNode feMorphology feOffset fePointLight",
      "feSpecularLighting feSpotLight feTile feTurbulence filterUnits",
      "foreignObject gradientTransform gradientUnits kernelMatrix",
      "kernelUnitLength lengthAdjust limitingConeAngle linearGradient",
      "markerHeight markerUnits markerWidth maskContentUnits maskUnits",
      "numOctaves pathLength patternContentUnits patternTransform patternUnits",
      "pointsAtX pointsAtY pointsAtZ preserveAlpha preserveAspectRatio",
      "primitiveUnits radialGradient refX refY specularConstant",
      "specularExponent spreadMethod startOffset stdDeviation stitchTiles",
      "surfaceScale systemLanguage tableValues targetX targetY textLength",
      "textPath viewBox xChannelSelector yChannelSelector"
    ),
    " "
  )[[1L]]
  for (name in names[vapply(tolower(names), grepl, NA, svg, fixed = TRUE)]) {
    svg <- gsub(
      paste0("(?<![\\w-])", tolower(name), "(?![\\w-])"),
      name,
      svg,
      perl = TRUE
    )
  }
  svg
}

.base64 <- function(uri) {
  text <- gsub("[^A-Za-z0-9+/]", "", sub("^[^,]*,", "", uri))
  value <- match(
    strsplit(text, "")[[1L]],
    c(LETTERS, letters, 0:9, "+", "/")
  ) -
    1L
  bytes <- (length(value) * 6L) %/% 8L
  value <- c(value, integer(-length(value) %% 4L))
  m <- matrix(value, 4L)
  n <- m[1L, ] * 262144L + m[2L, ] * 4096L + m[3L, ] * 64L + m[4L, ]
  as.raw(rbind(n %/% 65536L, n %/% 256L %% 256L, n %% 256L))[seq_len(bytes)]
}
