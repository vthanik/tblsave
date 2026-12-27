skip_without_flextable <- function() {
  skip_if_not_installed("flextable", "0.10.5")
  skip_if_not_installed("officer", "0.7.9")
}

flex <- function() {
  flextable::flextable(data.frame(
    a = c("x", "y", "z"),
    b = 1:3,
    c = c("s", "s", "t")
  ))
}

test_that("the look of a flextable reaches the file", {
  skip_without_flextable()
  tab <- flex() |>
    flextable::add_header_row(values = c("Span", ""), colwidths = c(2, 1)) |>
    flextable::font(fontname = "Arial", part = "all") |>
    flextable::color(i = 1, j = 1, color = "red") |>
    flextable::bold(i = 1, j = 1) |>
    flextable::bg(i = 2, j = 2, bg = "#FFFF99") |>
    flextable::fontsize(i = 2, j = 1, size = 14) |>
    flextable::align(j = 1, align = "center", part = "body") |>
    flextable::border(
      i = 3,
      j = 1,
      border.bottom = officer::fp_border("blue", width = 2)
    ) |>
    flextable::padding(i = 3, j = 1, padding.left = 20)
  cells <- docx_cells(tab)
  x <- docx_cell(cells, "x")
  expect_identical(x$color, "FF0000")
  expect_true(x$bold)
  expect_identical(x$align, "center")
  expect_false(docx_cell(cells, "y")$bold)
  expect_identical(docx_cell(cells, "2")$fill, "FFFF99")
  expect_identical(docx_cell(cells, "y")$size, 14)
  expect_identical(docx_cell(cells, "z")$bottom, "0000FF")
  expect_identical(docx_cell(cells, "z")$indent, 400)
  expect_identical(docx_cell(cells, "Span")$bottom, "666666")
})

test_that("pieces, merged cells and turned text of a flextable are kept", {
  skip_without_flextable()
  tab <- flex() |>
    flextable::compose(
      i = 1,
      j = 1,
      value = flextable::as_paragraph(
        "a",
        flextable::as_sup("2"),
        flextable::hyperlink_text("go", url = "https://example.org")
      )
    ) |>
    flextable::merge_v(j = "c") |>
    flextable::rotate(i = 2, j = 1, rotation = "btlr") |>
    flextable::rotate(i = 3, j = 1, rotation = "tbrl") |>
    flextable::line_spacing(i = 3, space = 2) |>
    flextable::height(i = 3, height = 1) |>
    flextable::hrule(i = 3, rule = "atleast")
  spec <- as_tabular(tab)
  run <- spec@imported$cells_ast[[1L]]@runs
  expect_identical(run[[2L]]$children[[1L]]$type, "sup")
  expect_identical(run[[3L]]$type, "link")
  nodes <- attr(spec@imported$body, "nodes")
  id <- unclass(spec@imported$body)
  at <- \(i, j) nodes[[id[[i, j]]]]
  expect_identical(at(2, 1)@rotate, 90)
  expect_identical(at(3, 1)@rotate, 270)
  expect_equal(at(3, 2)@row_height, 72)
  expect_gt(at(3, 2)@line_height, at(1, 2)@line_height)
  expect_identical(sum(docx_cells(tab)$text == "s"), 1L)
})

test_that("caption, notes and footer rows of a flextable find their place", {
  skip_without_flextable()
  tab <- flex() |>
    flextable::set_caption("Table 1") |>
    flextable::footnote(
      i = 1,
      j = 1,
      value = flextable::as_paragraph("a note"),
      ref_symbols = "a"
    ) |>
    flextable::add_footer_lines("Source")
  spec <- as_tabular(tab)
  expect_identical(spec@titles, "Table 1")
  expect_identical(spec@footnotes, c("aa note", "Source"))
  # A footer with a value in each column is a row, not a note.
  total <- flex() |>
    flextable::add_footer_row(
      values = c("All", "6", ""),
      colwidths = c(1, 1, 1)
    ) |>
    flextable::add_footer_lines("Source")
  spec <- as_tabular(total)
  expect_identical(nrow(spec@data), 4L)
  expect_identical(spec@footnotes, "Source")
})

test_that("widths of a flextable are those of its layout", {
  skip_without_flextable()
  width <- function(tab) {
    unname(vapply(as_grid(as_tabular(tab))@metadata$cols, \(c) c@width, 0))
  }
  as_grid <- tabular::as_grid
  tab <- flextable::width(flex(), width = c(1, 2, 0.5))
  expect_equal(width(tab), c(1, 2, 0.5))
  auto <- flextable::set_table_properties(tab, layout = "autofit")
  expect_true(all(width(auto) < 1))
  full <- flextable::set_table_properties(auto, layout = "autofit", width = 1)
  expect_equal(sum(width(full)), 9)
})

test_that("what a flextable has and paper has not is named", {
  skip_without_flextable()
  left <- flextable::set_table_properties(flex(), align = "left")
  expect_warning(as_tabular(left), "table on the left")
  expect_error(
    tblsave(left, "x.rtf", strict = TRUE),
    class = "tblsave_error_strict"
  )
  field <- flextable::compose(
    flex(),
    i = 1,
    j = 1,
    value = flextable::as_paragraph(flextable::as_word_field("PAGE"))
  )
  expect_warning(as_tabular(field), "Word field")
})

test_that("the width of a flextable over the page and its kept rows stay", {
  skip_without_flextable()
  spec <- as_tabular(flextable::set_table_properties(
    flex(),
    width = 1,
    layout = "autofit"
  ))
  meta <- tabular::as_grid(spec)@metadata
  expect_identical(meta$preset@width_mode, "window")
  tab <- flextable::keep_with_next(flex(), i = 1, value = TRUE)
  file <- withr::local_tempfile(fileext = ".docx")
  suppressMessages(tblsave(tab, file))
  doc <- xml2::read_xml(unz(file, "word/document.xml"))
  kept <- xml2::xml_find_all(doc, "//w:tr[.//w:keepNext]")
  expect_match(xml2::xml_text(kept), "x1s", all = FALSE)
  expect_no_match(xml2::xml_text(kept), "y2s")
})

test_that("a Word field and an equation are reported", {
  skip_without_flextable()
  tab <- flextable::compose(
    flex(),
    i = 1,
    j = 1,
    value = flextable::as_paragraph(flextable::as_word_field("PAGE"))
  )
  expect_warning(
    as_tabular(tab),
    "Word field",
    class = "tblsave_warning_loss"
  )
})

test_that("an equation prints as its source, not as NA (#5)", {
  skip_without_flextable()
  first <- function(...) {
    tab <- flextable::compose(
      flex(),
      i = 1,
      j = 1,
      value = flextable::as_paragraph("a ", ...)
    )
    expect_warning(out <- as_tabular(tab), class = "tblsave_warning_loss")
    trimws(tabular::as_grid(out)@pages[[1]]$cells_text[[1, 1]])
  }
  expect_identical(first(flextable::as_equation("E = mc^2")), "a E = mc^2")
  expect_identical(first(flextable::as_word_field("PAGE")), "a")
})
