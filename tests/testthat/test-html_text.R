pieces <- function(html, css = character(), room = 72) {
  cell <- xml2::xml_find_first(
    .parse_html(paste0("<table><tr><td>", html, "</td></tr></table>")),
    "//td"
  )
  styles <- .style_book()
  look <- .css_look(css, .root_look())
  out <- .collect(.html_pieces(cell, look, styles, room))
  list(value = out$value, losses = out$losses$what, styles = styles$table())
}
texts <- function(x) vapply(x$value, `[[`, "", "text")

test_that("marks become pieces with their own style", {
  x <- pieces("a <b>b</b> <i>c</i><u>d</u><s>e</s>")
  expect_identical(texts(x), c("a ", "b", " ", "c", "d", "e"))
  at <- \(k) x$styles[x$value[[k]]$style, ]
  expect_true(at(2)$bold)
  expect_true(at(4)$italic)
  expect_true(at(5)$underline)
  expect_true(at(6)$strike)
  expect_null(x$value[[1]]$style)
})

test_that("a style of the element beats the one of its tag", {
  x <- pieces("<b style='font-weight: normal'>a</b>")
  expect_identical(x$value, "a")
  x <- pieces("<a href='#x' style='color: red; text-decoration: none'>a</a>")
  expect_identical(x$styles$color, "#FF0000")
  expect_false(x$styles$underline)
})

test_that("raised and lowered text and links are kept", {
  x <- pieces(
    "H<sub>2</sub>O<sup>1</sup> <span style='vertical-align: super'>a</span>"
  )
  expect_identical(
    lapply(x$value, `[[`, "script"),
    list(NULL, "sub", NULL, "super", NULL, "super")
  )
  x <- pieces("a<span style='vertical-align: -2px'>b</span>")
  expect_identical(x$value[[2]]$script, "sub")
  x <- pieces("<a href='https://example.org'>go</a>")
  expect_identical(x$value[[1]]$link, "https://example.org")
  expect_identical(x$styles$color, "#0000EE")
  # Word underlines a link unless told not to.
  x <- pieces("<a href='https://x.org' style='text-decoration: none'>go</a>")
  expect_false(x$styles$underline)
  # An anchor without an address is plain text.
  expect_identical(pieces("<a name='x'>a</a>")$value, "a")
})

test_that("an unsafe link is dropped and named, its text stays", {
  for (href in c(
    "javascript:alert(1)",
    " JavaScript:x",
    "file:///etc/passwd",
    "data:text/html,x"
  )) {
    x <- pieces(sprintf("<a href='%s'>t</a>", href))
    expect_null(x$value[[1]]$link)
    expect_identical(texts(x), "t")
    expect_match(x$losses, "link target")
  }
})

test_that("white space is laid out as a browser does", {
  expect_identical(pieces("  a \n  b  ")$value, "a b")
  expect_identical(pieces("a<br>b")$value, "a\nb")
  expect_identical(pieces("<p>a</p><p>b</p>")$value, "a\nb")
  expect_identical(pieces("<div><div>a</div></div>b")$value, "a\nb")
  expect_identical(pieces("<b> </b>")$value, "")
  expect_identical(
    pieces("a  b", c("white-space" = "pre"))$value,
    "a  b"
  )
})

test_that("lists keep their marks and levels", {
  gap <- strrep("\u00a0", 5)
  expect_identical(
    pieces("<ul><li>a</li><li>b<ul><li>c</li></ul></li></ul>")$value,
    paste0(gap, "\u2022 a\n", gap, "\u2022 b\n", gap, gap, "\u2022 c")
  )
  expect_identical(
    pieces("<ol><li>a</li><li>b</li></ol>")$value,
    paste0(gap, "1. a\n", gap, "2. b")
  )
})

test_that("case changes and code are read", {
  expect_identical(
    pieces("ab <b style='text-transform: capitalize'>cd ef</b>")$value[[
      2
    ]]$text,
    "Cd Ef"
  )
  expect_identical(
    pieces("aB", c("text-transform" = "uppercase"))$value,
    "AB"
  )
  expect_identical(
    pieces("aB", c("text-transform" = "lowercase"))$value,
    "ab"
  )
  expect_identical(pieces("a <code>b</code>")$styles$font_family, "mono")
  expect_identical(pieces("a <mark>b</mark>")$styles$highlight, "#FFFF00")
})

test_that("small capitals are capitals of a smaller size (#10)", {
  got <- pieces("<b>Kitchener</b> 2", c("font-variant" = "small-caps"))
  text <- vapply(got$value, `[[`, "", "text")
  expect_identical(paste(text, collapse = ""), "KITCHENER 2")
  expect_identical(text[1:2], c("K", "ITCHENER"))
  size <- got$styles$font_size
  expect_equal(size[!is.na(size)], 12 * 0.8)
  # Text inside may switch it off again.
  off <- pieces(
    "<i style='font-variant: normal'>Ab</i>",
    c("font-variant" = "small-caps")
  )
  expect_identical(off$value[[1L]]$text, "Ab")
})

test_that("comments, scripts and controls do not print", {
  expect_identical(pieces("a<!-- x --><script>stop()</script>")$value, "a")
  expect_match(pieces("a<button>b</button>")$losses, "<button>")
})

test_that("a picture inside the page is kept with its size", {
  dot <- paste0(
    "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFBQIA",
    "X8jx0gAAAABJRU5ErkJggg=="
  )
  x <- pieces(sprintf(
    "<img src='data:image/png;base64,%s' alt='Dot' width='96' style='height: 0.5in'>",
    dot
  ))
  image <- x$value[[1]]
  expect_identical(image$image[2:4], charToRaw("PNG"))
  expect_length(image$image, 70L)
  expect_identical(image[-1], list(width = 1, height = 0.5, alt = "Dot"))
})

test_that("base64 is read at every length", {
  code <- c("TQ==", "TWE=", "TWFu")
  expect_identical(
    vapply(
      code,
      \(x) rawToChar(.base64(paste0("data:x,", x))),
      "",
      USE.NAMES = FALSE
    ),
    c("M", "Ma", "Man")
  )
})

test_that("a picture that is elsewhere is never fetched", {
  x <- pieces("a<img src='https://example.org/a.png'>")
  expect_identical(x$value, "a")
  expect_match(x$losses, "not inside the table")
  expect_match(
    pieces("a<img src='data:image/webp;base64,AA'>")$losses,
    "webp"
  )
})

test_that("an SVG is drawn, or named when it cannot be", {
  skip_if_not_installed("rsvg")
  svg <- "<svg width='10' height='10' viewbox='0 0 1 1'><rect width='1' height='1'/></svg>"
  x <- pieces(svg)
  expect_identical(x$value[[1]]$image[2:4], charToRaw("PNG"))
  expect_equal(x$value[[1]]$height, 10 * 0.75 / 72)
  expect_match(x$losses, "300 dpi")
  # A size in `em` and `currentColor` follow the text. HTML keeps the SVG name
  # line, so it must not be written twice.
  red <- c("font-size" = "18pt", "color" = "#FF0000")
  square <- function(fill) {
    svg <- "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 1 1' width='512' style='height: 1em; width: 2em'><rect width='1' height='1' fill='%s'/></svg>"
    pieces(sprintf(svg, fill), red)
  }
  x <- square("currentColor")
  expect_match(x$losses, "300 dpi")
  expect_equal(x$value[[1]]$width, 0.5)
  expect_equal(x$value[[1]]$height, 0.25)
  expect_identical(x$value[[1]]$image, square("#FF0000")$value[[1]]$image)
  expect_false(identical(
    x$value[[1]]$image,
    square("#000000")$value[[1]]$image
  ))
  # An HTML parser loses the capitals of SVG names.
  hatch <- "<svg width='9' height='9'><defs><pattern id='p' width='4' height='4' %s='userSpaceOnUse'><rect width='4' height='4' fill='red'/></pattern></defs><rect width='9' height='9' fill='url(#p)'/></svg>"
  expect_match(
    .svg_names("<a patternunits='x' refx='1'/>"),
    "patternUnits='x' refX"
  )
  blank <- pieces("<svg width='9' height='9'><g></g></svg>")
  expect_false(identical(
    pieces(sprintf(hatch, "patternUnits"))$value[[1]]$image,
    blank$value[[1]]$image
  ))
  expect_match(pieces("a<svg><rect</svg>")$losses, "SVG|cannot be drawn")
  uri <- "data:image/svg+xml;base64,PHN2ZyB4bWxucz0iaHR0cDovL3d3dy53My5vcmcvMjAwMC9zdmciIHdpZHRoPSIxIiBoZWlnaHQ9IjEiLz4="
  expect_type(pieces(sprintf("<img src='%s'>", uri))$value[[1]]$image, "raw")
  local_mocked_bindings(is_installed = \(...) FALSE, .package = "rlang")
  expect_match(pieces(paste0("a", svg))$losses, "install the rsvg")
})

# ---- text that a browser hides, boxes side by side (#3) ----------------------

test_that("hidden text does not print but keeps its room (#3)", {
  # Digits are as wide as a figure space, so the numbers still line up.
  right <- c("text-align" = "right")
  for (css in c("color: transparent", "visibility: hidden", "opacity: 0")) {
    html <- sprintf("21.0<span style='%s'>%%</span>", css)
    expect_identical(pieces(html, right)$value, "21.0\u2007", label = css)
    expect_length(pieces(html, right)$losses, 0L)
  }
  expect_identical(
    pieces("a<span style='color: transparent'>b</span>")$value,
    "a\u00a0\u00a0"
  )
  expect_identical(
    pieces("a<span style='display: none'>b<img src='x.png'></span>")$value,
    "a"
  )
  # Nothing in sight at all is an empty cell, and a child can come back.
  expect_identical(pieces("<b style='color: transparent'>12</b>")$value, "")
  x <- pieces("<i style='color:transparent'>1<b style='color:red'>2</b></i>")
  expect_identical(texts(x), c("\u00a0\u00a0", "2"))
})

test_that("boxes in a line stay in the line, without the space inside (#3)", {
  # As `gtExtras::fmt_pad_num()` writes a number.
  box <- function(align, text) {
    sprintf(
      "<span style='display:inline-block; text-align:%s; width:2ch'> %s </span>",
      align,
      text
    )
  }
  number <- function(whole, part) {
    paste0("<div>", box("right", whole), ".", box("left", part), "</div>")
  }
  expect_identical(pieces(number("22", "8"))$value, "22.8\u2007")
  expect_identical(pieces(number("2", ""))$value, "\u20072.\u2007\u2007")
  expect_identical(
    pieces("a <div style='display: inline'> b </div> c")$value,
    "a b c"
  )
  expect_identical(
    pieces("a<span style='display:block'>b</span>")$value,
    "a\nb"
  )
  row <- "<div style='display: flex'><div>a</div><div>b</div></div>"
  expect_identical(pieces(row)$value, "a b")
  column <- sub("flex", "flex; flex-direction: column", row)
  expect_identical(pieces(column)$value, "a\nb")
  # What floats left stands before the text around it.
  expect_identical(
    pieces(
      "b <div style='float: left'>a</div><div style='float: right'>c</div>"
    )$value,
    "a b c"
  )
  expect_length(
    pieces("<p style='float: left; flex-grow: 1'>a</p>")$losses,
    0L
  )
})

test_that("text under the mouse pointer is named as lost (#3)", {
  x <- pieces("<abbr title='More'>a</abbr>")
  expect_identical(x$value, "a")
  expect_match(x$losses, "mouse pointer")
  expect_length(pieces("<abbr title='a'>a</abbr>")$losses, 0L)
})

test_that("an empty coloured box is drawn (#3)", {
  skip_if_not_installed("rsvg")
  dot <- "<div style='height: 0.5em; width: 24px; background: %s; border-radius: 50%%'></div>"
  x <- pieces(paste0("a", sprintf(dot, "red")))
  image <- x$value[[3]]
  expect_equal(image$width, 0.25)
  expect_equal(image$height, 6 / 72)
  expect_match(x$losses, "a coloured box, saved as a 300 dpi picture")
  skip_if_not_installed("png")
  pixels <- png::readPNG(image$image)
  middle <- pixels[dim(pixels)[[1]] %/% 2, dim(pixels)[[2]] %/% 2, ]
  expect_equal(middle, c(1, 0, 0, 1))
  expect_equal(pixels[1, 1, 4], 0)
  # Without a size or a colour there is nothing to see.
  expect_identical(pieces(sprintf(dot, "transparent"))$value, "")
  expect_identical(pieces("<div style='background: red'></div>")$value, "")
})

test_that("a bar in percent is drawn on its track with its label (#3)", {
  skip_if_not_installed("rsvg")
  skip_if_not_installed("png")
  bar <- paste0(
    "<div style='background:#00FF00'>",
    "<div style='background:#0000FF; width:%s%%; height:16px'>%s</div></div>"
  )
  x <- pieces(sprintf(bar, 50, ""), room = 72)
  image <- Filter(\(p) !is.null(p$image), x$value)[[1]]
  expect_equal(image$width, 1)
  expect_equal(image$height, 12 / 72)
  pixels <- png::readPNG(image$image)
  across <- dim(pixels)[[2]]
  expect_equal(pixels[10, across %/% 4, 1:3], c(0, 0, 1))
  expect_equal(pixels[10, 3 * across %/% 4, 1:3], c(0, 1, 0))
  label <- "<span style='color: #FFFFFF; position:absolute; margin-left: 5px'>9%</span>"
  x <- pieces(sprintf(bar, 50, label), room = 72)
  drawn <- Filter(\(p) !is.null(p$image), x$value)[[1]]
  expect_identical(drawn$alt, "9%")
  expect_false(identical(drawn$image, image$image))
  # A bar of no length leaves its track.
  x <- pieces(sprintf(bar, 0, ""), room = 72)
  expect_equal(
    png::readPNG(Filter(\(p) !is.null(p$image), x$value)[[1]]$image)[
      10,
      3,
      1:3
    ],
    c(0, 1, 0)
  )
})

test_that("a formula is written on one line, once (#5)", {
  # As gt hands it over: MathML, its LaTeX source, and a drawing in HTML.
  katex <- function(math) {
    paste0(
      "<span class='katex'><span class='katex-mathml'><math><semantics>",
      "<mrow>%s</mrow><annotation encoding='application/x-tex'>\\source</annotation>",
      "</semantics></math></span><span class='katex-html' aria-hidden='true'>",
      "drawn</span></span>"
    ) |>
      sprintf(math)
  }
  mean <- paste0(
    "<mover accent='true'><mi>x</mi><mo>\u02c9</mo></mover><mo>=</mo>",
    "<mfrac><mn>1</mn><mi>n</mi></mfrac>",
    "<munderover><mo>\u2211</mo><mrow><mi>i</mi><mo>=</mo><mn>1</mn></mrow>",
    "<mi>n</mi></munderover><msub><mi>x</mi><mi>i</mi></msub>"
  )
  x <- pieces(katex(mean))
  expect_identical(
    paste(texts(x), collapse = ""),
    "x\u0304 = 1/n \u2211i = 1n xi"
  )
  marked <- function(x, how) {
    has <- vapply(x$value, \(p) identical(p$script, how), NA)
    paste(texts(x)[has], collapse = "")
  }
  expect_identical(marked(x, "sub"), "i = 1i")
  expect_identical(marked(x, "super"), "n")
  expect_match(x$losses, "formula")

  one <- function(math) paste(texts(pieces(katex(math))), collapse = "")
  # What a fraction or a root covers stays together.
  expect_identical(
    one(paste0(
      "<mfrac><mrow><mi>a</mi><mo>+</mo><mi>b</mi></mrow><mn>2</mn></mfrac>",
      "<msqrt><mi>n</mi></msqrt><mroot><mi>y</mi><mn>3</mn></mroot>"
    )),
    "(a + b)/2 \u221an 3\u221ay"
  )
  x <- pieces(katex(
    "<msubsup><mi>s</mi><mi>j</mi><mn>2</mn></msubsup><mo>&lt;</mo><mn>5</mn>"
  ))
  expect_identical(marked(x, "sub"), "j")
  expect_identical(marked(x, "super"), "2")
  expect_identical(paste(texts(x), collapse = ""), "sj2 < 5")
  expect_identical(
    pieces(katex(paste0(
      "<mtable><mtr><mtd><mn>1</mn></mtd><mtd><mn>2</mn></mtd></mtr>",
      "<mtr><mtd><mn>3</mn></mtd><mtd><mn>4</mn></mtd></mtr></mtable>"
    )))$value,
    "1, 2; 3, 4"
  )
})

test_that("a bar places its label as the web page does (#3)", {
  label <- function(css, text = "<b>9%</b>") {
    bar <- xml2::xml_find_first(
      .parse_html(sprintf("<div style='%s'>%s</div>", css, text)),
      "//div"
    )
    .bar_label(bar, .css_parse(css), .root_look(), "9%", 60, 12)
  }
  expect_match(label("color: red"), "x='0'.*text-anchor='start'.*bold")
  expect_match(label("text-align: right"), "x='60'.*text-anchor='end'")
  expect_match(label("text-align: center"), "x='30'.*text-anchor='middle'")
  expect_identical(label("color: red", "<i style='opacity: 0'>9%</i>"), "")
})

test_that("a coloured box without rsvg is named as lost (#3)", {
  local_mocked_bindings(is_installed = \(...) FALSE, .package = "rlang")
  x <- pieces("<div style='height: 9px; width: 9px; background: red'></div>")
  expect_match(x$losses, "install the rsvg package")
})

test_that("a mass number above an atomic number is raised (#12)", {
  # So gt and great_tables write the numbers of an isotope.
  pair <- paste0(
    "<span style='display:inline-block;font-size:60%;vertical-align:-0.25em'>",
    "14<br>6</span>C"
  )
  x <- pieces(pair)
  expect_identical(texts(x), c("14", "6", "C"))
  expect_identical(
    lapply(x$value, `[[`, "script"),
    list("super", "sub", NULL)
  )
  level <- sub("vertical-align:-0.25em", "", pair, fixed = TRUE)
  expect_true("\n" %in% texts(pieces(level)))
})
