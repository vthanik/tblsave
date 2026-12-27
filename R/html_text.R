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
.html_pieces <- function(node, look, styles) {
  pieces <- list()
  add <- function(text, at, script, link) {
    pieces[[length(pieces) + 1L]] <<- list(
      text = text,
      look = at,
      script = script,
      link = link
    )
  }
  walk <- function(node, at, script, link) {
    for (child in xml2::xml_contents(node)) {
      type <- xml2::xml_type(child)
      if (type %in% c("text", "cdata")) {
        text <- .css_case(xml2::xml_text(child), at$transform)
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
      if (tag == "br") {
        add("\n", at, NULL, NULL)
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
      css <- .css_parse(xml2::xml_attr(child, "style"))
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
      block <- tag %in% .block_tags
      if (block) {
        add("\r", at, NULL, NULL)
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
      walk(child, inside, mark, to)
      if (block) {
        add("\r", at, NULL, NULL)
      }
    }
  }
  walk(node, look, NULL, NULL)
  .finish_pieces(pieces, look, styles)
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
  if (is.na(href)) {
    return(NULL)
  }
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
  for (piece in pieces) {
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
