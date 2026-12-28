test_that("a style attribute is read with its shorthands", {
  css <- .css_parse(
    "padding: 1px 2px 3px; BORDER-top:2px solid rgb(1, 2, 3) !important; color:red; color:blue"
  )
  expect_identical(
    css[paste0("padding-", c("top", "right", "bottom", "left"))],
    c(
      "padding-top" = "1px",
      "padding-right" = "2px",
      "padding-bottom" = "3px",
      "padding-left" = "2px"
    )
  )
  expect_identical(css[["border-top-color"]], "rgb(1, 2, 3)")
  expect_identical(css[["border-top-style"]], "solid")
  expect_identical(css[["color"]], "blue")
  expect_identical(.css_parse(NA), character())
  expect_identical(.css_parse("border-style: ;"), character())
  # A semicolon inside brackets does not end a declaration.
  expect_identical(
    .css_parse("background: url(data:x;base64,AA); color: red")[["color"]],
    "red"
  )
  expect_identical(
    .css_parse("background: #abc")[["background-color"]],
    "#abc"
  )
})

test_that("lengths come out in points", {
  expect_identical(.css_length("4px"), 3)
  expect_identical(.css_length("1in"), 72)
  expect_identical(.css_length("50%", 10), 5)
  expect_identical(.css_length("2em", 10), 20)
  expect_identical(.css_length("2ex", 10), 10)
  expect_identical(.css_length("2ch", 10), 10)
  expect_identical(.css_length("0"), 0)
  expect_identical(.css_length("4"), NA_real_)
  expect_identical(.css_length("4vw"), NA_real_)
  expect_identical(.css_width(c("thin", "2px")), c(0.75, 1.5))
  expect_identical(.css_font_size("medium", 10), 12)
  expect_equal(.css_font_size("larger", 10), 12)
  expect_identical(.css_font_size("80%", 10), 8)
})

test_that("colours of every notation are read as CSS defines them", {
  hex <- \(x) {
    grDevices::rgb(t(.css_color(x)[1:3]))
  }
  expect_identical(hex("green"), "#008000")
  expect_identical(hex("GREY"), "#808080")
  expect_identical(hex("tomato"), "#FF6347")
  expect_identical(hex("#abc"), "#AABBCC")
  expect_identical(hex("rgb(10%, 20%, 30%)"), "#1A334D")
  expect_identical(hex("hsl(120, 100%, 25%)"), "#008000")
  expect_identical(.css_color("#00000080")[[4L]], 128 / 255)
  expect_identical(.css_color("rgba(0, 0, 0, 50%)")[[4L]], 0.5)
  expect_identical(.css_color("transparent")[[4L]], 0)
  expect_null(.css_color("no-such-colour"))
  expect_null(.css_color("rgb(1, x, 3)"))
  expect_null(.css_color("var(--a)"))
})

test_that("a see-through colour is mixed with the one behind it, and said", {
  out <- .collect(.css_flatten(c(0, 0, 0, 0.5), "#FFFFFF"))
  expect_identical(out$value, "#808080")
  expect_identical(out$losses$kind, "approximated")
  expect_identical(.css_flatten(c(0, 0, 0, 0), "#FFFFFF"), NA_character_)
})

test_that("a look inherits what CSS inherits and nothing else", {
  parent <- .css_look(
    .css_parse(
      "color: red; padding: 4px; background: yellow; font-weight: bold; border: 1px solid"
    ),
    .root_look()
  )
  child <- .css_look(character(), parent)
  expect_identical(child$color, "#FF0000")
  expect_true(child$bold)
  expect_identical(child$under, "#FFFF00")
  expect_null(child$padding_top)
  expect_length(child$border, 0L)
  expect_identical(parent$border$top$color, "#FF0000")
})

test_that("each text setting is read", {
  look <- \(css, ...) .css_look(.css_parse(css), .root_look(), ...)
  expect_true(look("font-style: oblique 10deg")$italic)
  expect_true(look("text-decoration: underline line-through")$strike)
  expect_identical(look("text-align: end")$align, "right")
  expect_identical(look("text-transform: uppercase")$transform, "uppercase")
  expect_false(look("white-space: nowrap")$wrap)
  expect_true(look("white-space: pre-wrap")$pre)
  expect_identical(look("text-indent: 8px")$indent, 6)
  expect_identical(look("line-height: 32px; font-size: 16px")$line_height, 2)
  expect_identical(look("line-height: 1.5")$line_height, 1.5)
  expect_null(look("line-height: normal")$line_height)
  expect_identical(look("vertical-align: TOP")$valign, "top")
  expect_false(look("font-weight: initial")$bold)
})

test_that("a sum in a style is worked out (#6)", {
  # great_tables writes the deeper indents of the row names this way.
  look <- \(css) .css_look(.css_parse(css), .root_look())
  expect_equal(look("text-indent: calc(17px * 3)")$indent, 51 * 0.75)
  expect_identical(.css_calc("calc(3 * 5px)"), "15px")
  expect_identical(.css_calc("calc(4px - 1px) 5px"), "3px 5px")
  expect_identical(.css_calc("calc(1px + 2px)"), "3px")
  expect_identical(.css_calc("calc(9px / 2)"), "4.5px")
  expect_identical(.css_calc("calc(1px - 4px)"), "-3px")
  expect_identical(.css_calc("calc(-1 * 4px)"), "-4px")
  # Two units, or two lengths multiplied, have no answer here.
  expect_identical(.css_calc("calc(1px + 2em)"), "calc(1px + 2em)")
  expect_identical(.css_calc("calc(2px * 2px)"), "calc(2px * 2px)")
  expect_identical(.css_calc("calc(100% - 4px)"), "calc(100% - 4px)")
})

test_that("a setting that paper cannot show is named", {
  lost <- \(css) {
    .collect(.css_look(.css_parse(css), .root_look()))$losses$what
  }
  expect_match(lost("transform: rotate(4deg)"), "transform: rotate")
  expect_match(lost("color: nonsense"), "color: nonsense")
  expect_match(lost("background-color: nonsense"), "background-color")
  expect_match(lost("text-decoration: overline"), "overline")
  expect_match(lost("font-weight: 300"), "300, saved as normal")
  expect_match(lost("line-height: calc(1px + 1em)"), "line-height")
  # Settings for the web page alone, or that say nothing.
  expect_length(lost("cursor: pointer; opacity: auto; width: 4px"), 0L)
})

test_that("a font list gives a font that a file can name", {
  expect_identical(.css_fonts("system-ui, 'Segoe UI', sans-serif"), "Arial")
  expect_identical(.css_fonts("ui-monospace, Menlo"), "mono")
  expect_identical(.css_fonts("ui-serif, Georgia"), "serif")
  expect_identical(
    .css_fonts("\"Fira Sans\", sans-serif"),
    c("Fira Sans", "sans")
  )
  expect_identical(.css_fonts("'Noto Color Emoji'"), "Arial")
  out <- .collect(.css_fonts("x}\\input{y}, serif"))
  expect_identical(out$value, "serif")
  expect_match(out$losses$what, "font `x")
  expect_identical(.collect(.css_fonts("a{b"))$value, "Arial")
})

test_that("a border without a width or with an odd colour is still drawn", {
  look <- .css_look(
    .css_parse("border-left-style: dotted; border-top: thick none red"),
    .root_look()
  )
  expect_identical(names(look$border), "left")
  expect_identical(look$border$left$width, 2.25)
  expect_length(
    .css_look(.css_parse("border: 0px solid red"), .root_look())$border,
    0L
  )
})

test_that("a font that Linux lacks is followed by its look-alikes", {
  expect_identical(
    .css_fonts("Courier, system-ui, Roboto, sans-serif"),
    c("Courier", "Courier New", "Liberation Mono", "Roboto", "sans")
  )
  expect_identical(
    .css_fonts("Times New Roman"),
    c("Times New Roman", "Liberation Serif")
  )
  # A font that the table names itself is not repeated.
  expect_identical(
    .css_fonts("Helvetica, Arial, Georgia"),
    c("Helvetica", "Arial", "Liberation Sans", "Georgia")
  )
})
