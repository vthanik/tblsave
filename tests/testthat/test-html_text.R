pieces <- function(html, css = character()) {
  cell <- xml2::xml_find_first(
    .parse_html(paste0("<table><tr><td>", html, "</td></tr></table>")),
    "//td"
  )
  styles <- .style_book()
  look <- .css_look(css, .root_look())
  out <- .collect(.html_pieces(cell, look, styles))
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
