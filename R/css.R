# css.R: from CSS to the properties of `tabular::new_tabular()`.

.sides <- c("top", "right", "bottom", "left")

# CSS names that R does not know, or knows as another colour.
.css_names <- c(
  aqua = "#00FFFF",
  crimson = "#DC143C",
  fuchsia = "#FF00FF",
  gray = "#808080",
  green = "#008000",
  grey = "#808080",
  indigo = "#4B0082",
  lime = "#00FF00",
  maroon = "#800000",
  olive = "#808000",
  purple = "#800080",
  rebeccapurple = "#663399",
  silver = "#C0C0C0",
  teal = "#008080"
)

# A `style` attribute as a named character vector, shorthands written out.
# A later declaration of the same property wins.
.css_parse <- function(x) {
  if (is.na(x) || !nzchar(x)) {
    return(character())
  }
  # A semicolon inside quotes or brackets, as in `url(data:;base64,)`, stays.
  parts <- regmatches(
    x,
    gregexpr("(?:[^;\"'(]|\"[^\"]*\"|'[^']*'|\\([^)]*\\))+", x, perl = TRUE)
  )[[1L]]
  parts <- parts[grepl(":", parts, fixed = TRUE)]
  name <- tolower(trimws(sub(":.*", "", parts)))
  value <- trimws(sub("^[^:]*:", "", parts))
  value <- sub("\\s*!\\s*important$", "", value, ignore.case = TRUE)
  value <- .css_calc(value)
  out <- character()
  for (k in seq_along(name)) {
    one <- .css_longhand(name[[k]], value[[k]])
    out[names(one)] <- one
  }
  out
}

# Values of a shorthand, keeping `rgb(1, 2, 3)` in one piece.
.css_words <- function(x) {
  regmatches(x, gregexpr("(?:[^\\s(]|\\([^)]*\\))+", x, perl = TRUE))[[1L]]
}

.css_longhand <- function(name, value) {
  words <- .css_words(value)
  # One to four values: all sides, top and side, and so on.
  four <- function(prefix, suffix) {
    v <- rep_len(words, 4L)
    if (length(words) == 3L) {
      v[[4L]] <- words[[2L]]
    }
    stats::setNames(v, paste0(prefix, .sides, suffix))
  }
  if (length(words) == 0L) {
    return(character())
  }
  if (name == "padding") {
    return(four("padding-", ""))
  }
  if (name %in% c("border-style", "border-width", "border-color")) {
    return(four("border-", sub("border", "", name)))
  }
  if (name %in% c("border", paste0("border-", .sides))) {
    kind <- ifelse(
      words %in% c(names(.border_rank), "hidden"),
      "style",
      ifelse(!is.na(.css_width(words)), "width", "color")
    )
    one <- c(style = "none", width = "medium", color = "currentcolor")
    one[kind] <- words
    side <- if (name == "border") paste0("border-", .sides) else name
    keys <- as.vector(outer(names(one), side, \(a, b) paste0(b, "-", a)))
    return(stats::setNames(rep(unname(one), length(side)), keys))
  }
  if (name == "background" && !is.null(.css_color(value))) {
    name <- "background-color"
  }
  if (name %in% c("text-decoration-line", "text-decoration")) {
    name <- "text-decoration"
  }
  stats::setNames(value, name)
}

# `calc(1 * 0.1em)`, `calc(17px * 3)` and `calc(5px + 1px)` worked out. A sum
# of two units, such as `calc(100% - 4px)`, stays as it is.
.css_calc <- function(x) {
  sum <- paste0(
    "calc\\(\\s*(-?[0-9.]+)([a-z%]*)\\s*([-+*/])",
    "\\s*(-?[0-9.]+)([a-z%]*)\\s*\\)"
  )
  at <- gregexpr(sum, x)
  regmatches(x, at) <- lapply(regmatches(x, at), \(found) {
    part <- \(n) sub(sum, paste0("\\", n), found)
    a <- as.numeric(part(1L))
    b <- as.numeric(part(4L))
    unit <- part(2L)
    other <- part(5L)
    sign <- part(3L)
    adds <- sign %in% c("+", "-")
    known <- ifelse(adds, unit == other, !nzchar(unit) | !nzchar(other))
    value <- ifelse(sign == "+", a + b, a - b)
    value <- ifelse(sign == "*", a * b, value)
    value <- ifelse(sign == "/", a / b, value)
    ifelse(known, paste0(value, unit, ifelse(adds, "", other)), found)
  })
  x
}

# A length in points; NA when it is not one. `base` is what "%" and "em"
# are measured against.
.css_length <- function(x, base = 12) {
  x <- tolower(trimws(x))
  number <- suppressWarnings(as.numeric(sub("[a-z%]+$", "", x)))
  unit <- sub("^[-+0-9.]+", "", x)
  size <- c(
    px = 0.75,
    pt = 1,
    `in` = 72,
    cm = 72 / 2.54,
    mm = 72 / 25.4,
    pc = 12,
    rem = 12,
    em = base,
    # The height of an x and the width of a 0, about half the font size.
    ex = base / 2,
    ch = base / 2,
    `%` = base / 100
  )
  if (is.na(number)) {
    return(NA_real_)
  }
  if (!nzchar(unit)) {
    return(if (number == 0) 0 else NA_real_)
  }
  if (unit %in% names(size)) number * size[[unit]] else NA_real_
}

.css_font_size <- function(x, base) {
  named <- c(
    `xx-small` = 9,
    `x-small` = 10,
    small = 13,
    medium = 16,
    large = 18,
    `x-large` = 24,
    `xx-large` = 32,
    `xxx-large` = 48
  )
  relative <- c(smaller = 1 / 1.2, larger = 1.2)
  if (x %in% names(named)) {
    named[[x]] * 0.75
  } else if (x %in% names(relative)) {
    base * relative[[x]]
  } else {
    .css_length(x, base)
  }
}

# Border widths in points, for several values at once.
.css_width <- function(x) {
  named <- c(thin = 0.75, medium = 2.25, thick = 3.75)
  vapply(
    x,
    \(v) if (v %in% names(named)) named[[v]] else .css_length(v),
    0,
    USE.NAMES = FALSE
  )
}

# A colour as c(red, green, blue, alpha) from 0 to 1, or NULL.
.css_color <- function(x) {
  x <- tolower(trimws(x))
  if (x == "transparent") {
    return(c(0, 0, 0, 0))
  }
  if (x %in% names(.css_names)) {
    x <- .css_names[[x]]
  }
  if (grepl("^#([0-9a-f]{3,4}|[0-9a-f]{6}|[0-9a-f]{8})$", x)) {
    digits <- strsplit(substring(x, 2L), "")[[1L]]
    if (length(digits) <= 4L) {
      digits <- rep(digits, each = 2L)
    }
    pairs <- paste0(digits[c(TRUE, FALSE)], digits[c(FALSE, TRUE)])
    out <- strtoi(pairs, 16L) / 255
    return(if (length(out) == 3L) c(out, 1) else out)
  }
  if (grepl("^(rgb|hsl)a?\\(.*\\)$", x)) {
    raw <- strsplit(gsub("^[a-z]+\\(|\\)$", "", x), "[ ,/]+")[[1L]]
    raw <- raw[nzchar(raw)]
    pct <- endsWith(raw, "%")
    value <- suppressWarnings(as.numeric(sub("(%|deg)$", "", raw)))
    if (!length(value) %in% 3:4 || anyNA(value)) {
      return(NULL)
    }
    alpha <- if (length(value) == 4L) {
      value[[4L]] / (if (pct[[4L]]) 100 else 1)
    } else {
      1
    }
    if (startsWith(x, "rgb")) {
      rgb <- value[1:3] / ifelse(pct[1:3], 100, 255)
    } else {
      # From hue, saturation and lightness, as CSS Color 4 defines it.
      s <- value[[2L]] / 100
      l <- value[[3L]] / 100
      k <- (c(0, 8, 4) + value[[1L]] / 30) %% 12
      rgb <- l - s * min(l, 1 - l) * pmax(-1, pmin(k - 3, 9 - k, 1))
    }
    return(pmin(pmax(c(rgb, alpha), 0), 1))
  }
  if (!x %in% grDevices::colors()) {
    return(NULL)
  }
  c(grDevices::col2rgb(x)[, 1L] / 255, 1)
}

# A colour laid over an opaque one, as "#RRGGBB". NA when nothing shows.
.css_flatten <- function(color, under) {
  if (color[[4L]] == 0) {
    return(NA_character_)
  }
  if (color[[4L]] < 1) {
    .lose(
      "approximated",
      "a see-through colour, mixed with the colour behind it"
    )
  }
  under <- grDevices::col2rgb(under)[, 1L] / 255
  mix <- color[1:3] * color[[4L]] + under * (1 - color[[4L]])
  grDevices::rgb(mix[[1L]], mix[[2L]], mix[[3L]])
}

# Properties that place a table on a web page and mean nothing on paper.
.css_web <- c(
  "-moz-box-sizing",
  "-webkit-box-sizing",
  "-webkit-overflow-scrolling",
  "empty-cells",
  "pointer-events",
  "-moz-osx-font-smoothing",
  "-webkit-font-smoothing",
  "-ms-writing-mode",
  "-webkit-writing-mode",
  "align-content",
  "align-items",
  "align-self",
  "bottom",
  "clear",
  "flex",
  "flex-basis",
  "flex-direction",
  "flex-flow",
  "flex-grow",
  "flex-shrink",
  "flex-wrap",
  "float",
  "gap",
  "justify-content",
  "justify-items",
  "right",
  "border-collapse",
  "border-spacing",
  "box-sizing",
  "break-inside",
  "caption-side",
  "cursor",
  "display",
  "left",
  "margin",
  "margin-bottom",
  "margin-left",
  "margin-right",
  "margin-top",
  "max-height",
  "max-width",
  "min-height",
  "min-width",
  "order",
  "overflow",
  "overflow-wrap",
  "overflow-x",
  "overflow-y",
  "page-break-inside",
  "position",
  "table-layout",
  "top",
  "user-select",
  "width",
  "word-break",
  "word-wrap",
  "z-index",
  "font-variant-numeric",
  "font-feature-settings",
  "text-decoration-thickness",
  "text-decoration-color",
  "text-decoration-style",
  "text-underline-position"
)

# Fonts that only a browser has. They stand for "the system's own font".
.web_fonts <- c(
  "system-ui",
  "-apple-system",
  "blinkmacsystemfont",
  "ui-sans-serif",
  "ui-rounded",
  "ui-serif",
  "ui-monospace"
)

# Fonts of the same widths, for a computer without the named one. Linux has the
# Liberation fonts and none of the others.
.like_fonts <- list(
  courier = c("Courier New", "Liberation Mono"),
  `courier new` = "Liberation Mono",
  times = c("Times New Roman", "Liberation Serif"),
  `times new roman` = "Liberation Serif",
  helvetica = c("Arial", "Liberation Sans"),
  arial = "Liberation Sans"
)

.css_fonts <- function(x) {
  fonts <- trimws(gsub("[\"']", "", strsplit(x, ",", fixed = TRUE)[[1L]]))
  # tabular refuses these, since a font name goes into the file as it is.
  odd <- grepl("[][\\\\{}<>;$%#&~^`|]|[[:cntrl:]]", fonts)
  if (any(odd)) {
    .lose("dropped", paste0("the font `", fonts[odd][[1L]], "`"))
    fonts <- fonts[!odd]
  }
  if (length(fonts) == 0L) {
    return("Arial")
  }
  generic <- c(`sans-serif` = "sans", serif = "serif", monospace = "mono")
  if (tolower(fonts[[1L]]) %in% .web_fonts) {
    first <- c(`ui-serif` = "serif", `ui-monospace` = "mono")[tolower(fonts[[
      1L
    ]])]
    return(if (is.na(first)) "Arial" else unname(first))
  }
  fonts <- fonts[
    !tolower(fonts) %in% .web_fonts & !grepl("Emoji|Symbol", fonts)
  ]
  known <- match(tolower(fonts), names(generic))
  fonts[!is.na(known)] <- generic[known[!is.na(known)]]
  if (length(fonts) == 0L) {
    return("Arial")
  }
  unique(unlist(lapply(fonts, \(font) c(font, .like_fonts[[tolower(font)]]))))
}

# The look of an element: what it declares over what it inherits. Colours
# are opaque, sizes in points. `under` is the colour behind the text.
.css_look <- function(css, parent) {
  out <- parent[c(
    "color",
    "under",
    "font_family",
    "font_size",
    "bold",
    "italic",
    "underline",
    "strike",
    "align",
    "transform",
    "small_caps",
    "wrap",
    "pre",
    "indent",
    "indent_share",
    "line_height",
    "clear",
    "hidden"
  )]
  # A heading cell is bold until something says otherwise.
  if (identical(unname(css["font-weight"]), "initial")) {
    css[["font-weight"]] <- "normal"
  }
  css <- css[!css %in% c("inherit", "initial", "unset", "")]
  has <- function(name) name %in% names(css)
  if (has("font-size")) {
    size <- .css_font_size(css[["font-size"]], parent$font_size)
    if (!is.na(size) && size > 0) {
      out$font_size <- size
    }
  }
  for (name in names(css)) {
    value <- css[[name]]
    low <- tolower(value)
    keep <- TRUE
    if (name == "background-color") {
      color <- .css_color(value)
      keep <- !is.null(color)
      if (keep) {
        out$background <- .css_flatten(color, out$under)
        if (!is.na(out$background)) {
          out$under <- out$background
        }
      }
    } else if (name == "font-family") {
      out$font_family <- .css_fonts(value)
    } else if (name == "font-weight") {
      number <- suppressWarnings(as.numeric(low))
      out$bold <- low %in% c("bold", "bolder") || isTRUE(number >= 600)
      if (!is.na(number) && !number %in% c(400, 700) || low == "lighter") {
        .lose(
          "approximated",
          paste0(
            "font weight ",
            low,
            ", saved as ",
            if (out$bold) "bold" else "normal"
          )
        )
      }
    } else if (name == "font-style") {
      out$italic <- low == "italic" || startsWith(low, "oblique")
    } else if (name == "text-decoration") {
      line <- .css_words(low)
      if ("underline" %in% line) {
        out$underline <- TRUE
      }
      if ("line-through" %in% line) {
        out$strike <- TRUE
      }
      keep <- !"overline" %in% line
    } else if (name == "text-align") {
      align <- c(start = "left", end = "right")[low]
      align <- if (is.na(align)) low else align[[1L]]
      keep <- align %in% c("left", "center", "right", "justify")
      if (keep) {
        out$align <- align
      }
    } else if (name == "vertical-align") {
      out$valign <- low
    } else if (name == "text-transform") {
      keep <- low %in% c("none", "uppercase", "lowercase", "capitalize")
      if (keep) {
        out$transform <- low
      }
    } else if (name == "font-variant") {
      keep <- low %in% c("normal", "none", "small-caps")
      out$small_caps <- low == "small-caps"
    } else if (name == "white-space") {
      out$wrap <- !low %in% c("nowrap", "pre")
      out$pre <- low %in% c("pre", "pre-wrap", "pre-line", "break-spaces")
    } else if (name == "text-indent") {
      # A share of the column width, which .finish() knows.
      share <- endsWith(low, "%")
      out$indent_share <- if (share) .css_length(low, 1)
      out$indent <- if (share) 0 else .css_length(low, out$font_size)
      keep <- !is.na(out$indent) && !anyNA(out$indent_share)
    } else if (name == "line-height") {
      number <- suppressWarnings(as.numeric(low))
      if (is.na(number)) {
        number <- .css_length(low, out$font_size) / out$font_size
      }
      if (low == "normal") {
        out["line_height"] <- list(NULL)
      } else {
        keep <- !is.na(number)
        # `0` keeps a raised mark from pushing its line apart.
        if (keep && number > 0) {
          out$line_height <- number
        }
      }
    } else if (name == "writing-mode") {
      # Text that reads down; turned half round, it reads up.
      half <- has("transform") &&
        grepl("rotate(180deg)", css[["transform"]], fixed = TRUE)
      if (startsWith(low, "vertical")) {
        out$rotate <- if (half) 90 else 270
      }
    } else if (name == "visibility") {
      out$hidden <- low %in% c("hidden", "collapse")
    } else if (name == "opacity" && low %in% c("0", "0%")) {
      out$hidden <- TRUE
    } else if (name == "transform") {
      keep <- low == "none" || has("writing-mode")
    } else if (name == "height") {
      height <- if (!endsWith(low, "%")) .css_length(low, out$font_size)
      out$row_height <- if (isTRUE(height > 0)) height
    } else if (startsWith(name, "padding-")) {
      out[[sub("-", "_", name)]] <- .css_length(low, out$font_size)
    } else if (
      !name %in% c("color", "font-size", .css_web) &&
        # A browser's own spelling of a setting that stands beside it.
        !grepl("^-(webkit|moz|ms|o)-", name) &&
        !grepl("^border-(top|right|bottom|left)-(style|width|color)$", name)
    ) {
      keep <- low %in% c("none", "normal", "auto", "0", "0px")
    }
    if (!keep) {
      .lose("dropped", paste0("the CSS setting `", name, ": ", value, "`"))
    }
  }
  # The text colour is laid over the background of the same element.
  if (has("color")) {
    color <- .css_color(css[["color"]])
    if (is.null(color)) {
      .lose(
        "dropped",
        paste0("the CSS setting `color: ", css[["color"]], "`")
      )
    } else {
      out$color <- .css_flatten(color, out$under)
      out$clear <- is.na(out$color)
    }
  }
  out$border <- .css_borders(css, out)
  out
}

# Rank of the border styles where cells meet; CSS 2.1, section 17.6.2.1.
.border_rank <- c(
  none = 0,
  inset = 1,
  groove = 2,
  outset = 3,
  ridge = 4,
  dotted = 5,
  dashed = 6,
  solid = 7,
  double = 8
)

# The four sides as a list of list(style, width, color); NULL for no border.
# A see-through line has the colour NA: it still wins over a weaker one.
.css_borders <- function(css, look) {
  out <- list()
  for (side in .sides) {
    get <- function(what, other) {
      name <- paste("border", side, what, sep = "-")
      if (name %in% names(css)) tolower(css[[name]]) else other
    }
    style <- get("style", "none")
    if (style == "none" || !style %in% c(names(.border_rank), "hidden")) {
      next
    }
    width <- .css_width(get("width", "medium"))
    color <- get("color", "currentcolor")
    color <- if (color == "currentcolor") {
      look$color
    } else {
      .css_flatten(.css_color(color) %||% c(0, 0, 0, 1), look$under)
    }
    if (style == "hidden" || isTRUE(width > 0)) {
      out[[side]] <- list(style = style, width = width, color = color)
    }
  }
  out
}
