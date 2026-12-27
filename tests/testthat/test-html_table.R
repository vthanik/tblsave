read <- function(html, title = "t", group = "g") {
  table <- xml2::xml_find_first(.parse_html(html), "//table")
  has <- \(class) \(rows) xml2::xml_attr(rows, "class") %in% class
  .collect(.read_html_table(table, has(title), has(group)))$value
}
look_of <- function(x, part, at) x$styles[x[[part]]$style[at], ]

test_that("spans in both directions become merged cells", {
  x <- read(
    "<table><thead><tr><th rowspan=2>a</th><th colspan=2>b</th></tr>
     <tr><th>c</th><th>d</th></tr></thead>
     <tbody><tr><td rowspan=9>e</td><td>f</td><td>g</td></tr>
     <tr><td colspan=2>h</td></tr></tbody></table>"
  )
  expect_identical(unlist(x$header$text), c("a", "", "b", "c", "", "d"))
  same <- \(m, a, b) expect_identical(m[a[1], a[2]], m[b[1], b[2]])
  same(x$header$merge, c(1, 1), c(2, 1))
  same(x$header$merge, c(1, 2), c(1, 3))
  # A span that runs past the end stops at the end.
  same(x$body$merge, c(1, 1), c(2, 1))
  same(x$body$merge, c(2, 2), c(2, 3))
  expect_identical(dim(x$body$merge), c(2L, 3L))
})

test_that("where two borders meet, the stronger is drawn on both sides", {
  x <- read(
    "<table><tbody>
     <tr><td style='border-bottom: 1px solid red'>a</td></tr>
     <tr><td style='border-top: 3px dashed blue'>b</td></tr>
     <tr style='border-top: 1px dotted green'><td>c</td></tr></tbody></table>"
  )
  expect_identical(look_of(x, "body", 1)$border_bottom_color, "#0000FF")
  expect_identical(look_of(x, "body", 2)$border_top_style, "dashed")
  expect_identical(look_of(x, "body", 2)$border_bottom_color, "#008000")
  expect_identical(look_of(x, "body", 3)$border_top_style, "dotted")
})

test_that("a hidden border beats every other", {
  x <- read(
    "<table><tbody><tr><td style='border-right: 9px solid red'>a</td>
     <td style='border-left: hidden'>b</td></tr></tbody></table>"
  )
  expect_false(any(grepl("border", names(x$styles))))
})

test_that("borders of the table and its sections go to the outer cells", {
  x <- read(
    "<table style='border-left: 2px solid red'>
     <tbody style='border-bottom: 2px solid blue'>
     <tr><td>a</td><td>b</td></tr></tbody></table>"
  )
  expect_identical(look_of(x, "body", 1)$border_left_color, "#FF0000")
  expect_identical(look_of(x, "body", 2)$border_left_color, NA_character_)
  expect_identical(look_of(x, "body", 2)$border_bottom_color, "#0000FF")
})

test_that("an odd border style is drawn solid, and a double one by its lines", {
  expect_identical(
    .border_columns(
      list(style = "double", width = 3, color = "#000000"),
      "top"
    )[[2]],
    1
  )
  out <- .collect(.border_columns(
    list(style = "ridge", width = 1, color = "#000000"),
    "top"
  ))
  expect_identical(out$value[[1]], "solid")
  expect_match(out$losses$what, "ridge")
})

test_that("a line between the table and its notes is drawn once", {
  x <- read(
    "<table><thead><tr class=t><td style='border-bottom: 1px solid'>T1</td></tr>
     <tr class=t><td style='border-bottom: 1px solid'>T2</td></tr>
     <tr><th>h</th></tr></thead><tbody><tr><td>a</td></tr></tbody>
     <tfoot><tr><td style='border-top: 1px solid; border-bottom: 2px solid red'>n</td></tr></tfoot></table>"
  )
  style <- \(part, at, side) {
    look_of(x, part, at)[[paste0("border_", side, "_style")]]
  }
  expect_identical(style("titles", 1, "bottom"), "solid")
  expect_identical(style("titles", 2, "top"), NA_character_)
  expect_identical(style("titles", 2, "bottom"), NA_character_)
  expect_identical(style("header", 1, "top"), "solid")
  expect_identical(style("body", 1, "bottom"), "solid")
  expect_identical(style("footnotes", 1, "top"), NA_character_)
  expect_identical(style("footnotes", 1, "bottom"), "solid")
})

test_that("heading cells are bold and centred until their style says no", {
  x <- read(
    "<table><tbody><tr><th>a</th><th style='font-weight: normal; text-align: left'>b</th></tr></tbody></table>"
  )
  expect_true(look_of(x, "body", 1)$bold)
  expect_identical(look_of(x, "body", 1)$align, "center")
  expect_false(look_of(x, "body", 2)$bold)
  expect_identical(look_of(x, "body", 2)$align, "left")
})

test_that("a caption is the first title, with its marks", {
  x <- read(
    "<table><caption style='color: red'><b>C</b></caption><tbody><tr><td>a</td></tr></tbody></table>"
  )
  expect_identical(x$titles$text[[1]][[1]]$text, "C")
  expect_identical(look_of(x, "titles", 1)$align, "center")
  expect_identical(look_of(x, "titles", 1)$color, "#FF0000")
})

test_that("figure spaces become decimal alignment", {
  x <- read(
    "<table><tbody><tr><td>1.5\u2007</td><td>x</td></tr><tr><td>\u200710.25</td><td>y</td></tr><tr><td>NE\u2007</td><td>z</td></tr></tbody></table>"
  )
  expect_identical(unlist(x$body$text[1:2, 1]), c("1.5", "10.25"))
  expect_true(look_of(x, "body", 1)$decimal)
  expect_identical(look_of(x, "body", 4)$decimal, NA)
})

test_that("a group row stays with the next row", {
  x <- read(
    "<table><tbody><tr class=g><td>G</td></tr><tr><td>a</td></tr><tr class=g><td>H</td></tr></tbody></table>"
  )
  expect_identical(x$keep, c(TRUE, FALSE, FALSE))
  expect_null(read("<table><tbody><tr><td>a</td></tr></tbody></table>")$keep)
})

test_that("a see-through line hides the line it wins over (#3)", {
  html <- paste0(
    "<table><tbody style='border-bottom: 1px solid red'>",
    "<tr><td style='border-bottom: 2px solid %s'>a</td></tr></tbody></table>"
  )
  bottom <- function(color) {
    table <- xml2::xml_find_first(
      .parse_html(sprintf(html, color)),
      "//table"
    )
    args <- .collect(.read_html_table(table))$value
    args$styles$border_bottom_color[args$body$style[1, 1]]
  }
  expect_identical(bottom("#0000FF"), "#0000FF")
  expect_true(is.null(bottom("#0000FF00")) || is.na(bottom("#0000FF00")))
})

test_that("a cell whose own text is hidden prints nothing (#3)", {
  html <- "<table><tr><td>a</td><td style='color: transparent'>12</td></tr></table>"
  table <- xml2::xml_find_first(.parse_html(html), "//table")
  args <- .collect(.read_html_table(table))$value
  expect_identical(args$body$text[1, ], list("a", ""))
})
