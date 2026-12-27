skip_without_huxtable <- function() {
  skip_if_not_installed("huxtable", "6.0.2")
}

hux <- function() {
  huxtable::hux(a = c("x", "y"), b = c(1.5, 22.25), add_colnames = TRUE)
}

test_that("the look of a huxtable reaches the file", {
  skip_without_huxtable()
  tab <- hux() |>
    huxtable::set_font("Arial") |>
    huxtable::set_bold(1, huxtable::everywhere) |>
    huxtable::set_text_color(2, 1, "red") |>
    huxtable::set_background_color(3, 1, "#FFFF99") |>
    huxtable::set_bottom_border(3, 1, huxtable::brdr(2, "solid", "blue")) |>
    huxtable::set_align(2, 1, "center") |>
    huxtable::set_font_size(3, 1, 14) |>
    huxtable::set_rotation(3, 1, 90)
  spec <- as_tabular(tab)
  cells <- docx_cells(tab)
  expect_identical(docx_cell(cells, "x")$color, "FF0000")
  expect_identical(docx_cell(cells, "x")$align, "center")
  y <- docx_cell(cells, "y")
  expect_identical(y$fill, "FFFF99")
  expect_identical(y$bottom, "0000FF")
  expect_identical(y$size, 14)
  # The column names are the header; numbers keep the format of huxtable.
  expect_identical(nrow(spec@data), 2L)
  expect_true(docx_cell(cells, "a")$bold)
  expect_true("22.2" %in% cells$text)
})

test_that("caption, notes and merged cells of a huxtable are kept", {
  skip_without_huxtable()
  tab <- hux() |>
    huxtable::set_caption("Table 1") |>
    huxtable::merge_cells(3, 1:2) |>
    huxtable::set_cell_note(2, 1, "a note") |>
    huxtable::add_table_note("Source")
  spec <- as_tabular(tab)
  expect_identical(spec@titles, "Table 1")
  expect_length(spec@footnotes, 2L)
  expect_match(spec@footnotes, "a note|Source")
  cells <- docx_cells(tab)
  expect_identical(sum(cells$text == "y"), 1L)
  expect_false("22.2" %in% cells$text)
})

test_that("a huxtable column aligned on its decimal mark stays so", {
  skip_without_huxtable()
  tab <- huxtable::set_align(hux(), 2:3, 2, ".")
  spec <- as_tabular(tab)
  nodes <- attr(spec@imported$body, "nodes")
  id <- unclass(spec@imported$body)
  expect_true(nodes[[id[[1L, 2L]]]]@decimal)
  expect_false(isTRUE(nodes[[id[[1L, 1L]]]]@decimal))
})

test_that("a name in a decimal column of a huxtable gets no gap", {
  skip_without_huxtable()
  tab <- huxtable::hux(a = c("Mazda RX4", "12.25"), add_colnames = FALSE)
  cells <- docx_cells(huxtable::set_align(tab, "."))
  expect_identical(cells$text[[1L]], "Mazda RX4")
})

test_that("header rows further down a huxtable stay where they are", {
  skip_without_huxtable()
  tab <- huxtable::hux(a = c("Price", "Plum", "1.80"), add_colnames = FALSE)
  huxtable::header_rows(tab) <- c(FALSE, TRUE, FALSE)
  expect_identical(docx_cells(tab)$text, c("Price", "Plum", "1.80"))
})

test_that("widths of a huxtable are shares of the page", {
  skip_without_huxtable()
  width <- function(tab) {
    grid <- tabular::as_grid(as_tabular(tab))
    unname(vapply(grid@metadata$cols, \(c) c@width, 0))
  }
  tab <- huxtable::set_col_width(hux(), c(0.25, 0.75))
  # Without a table width, huxtable's own RTF and Word files take half a page.
  expect_equal(width(tab), 4.5 * c(0.25, 0.75))
  huxtable::width(tab) <- 1
  expect_equal(width(tab), 9 * c(0.25, 0.75))
})

test_that("Markdown and markup in a huxtable follow its own switches", {
  skip_without_huxtable()
  tab <- huxtable::hux(a = c("**b**", "**c**"), add_colnames = FALSE)
  tab <- huxtable::set_markdown(tab, 1, 1, TRUE)
  cells <- docx_cells(tab)
  expect_true(docx_cell(cells, "b")$bold)
  expect_false(docx_cell(cells, "**c**")$bold)
})

test_that("a huxtable at the side of the page is reported", {
  skip_without_huxtable()
  expect_warning(
    as_tabular(huxtable::set_position(hux(), "right")),
    "table on the right"
  )
})

test_that("a huxtable width in its own unit is kept", {
  skip_if_not_installed("huxtable", "6.0.2")
  tab <- huxtable::huxtable(a = "1", b = "2", add_colnames = FALSE)
  expect_identical(.hux_width(huxtable::set_width(tab, 0.4)), "40%")
  expect_identical(.hux_width(huxtable::set_width(tab, "300pt")), "300pt")
  expect_identical(.hux_width(tab), "auto")
  huxtable::col_width(tab) <- c(0.3, 0.7)
  expect_identical(.hux_width(tab), "50%")
})

test_that("lines on a box inside a cell are kept", {
  skip_without_huxtable()
  # tidytlg draws the lines around its title and notes this way.
  tab <- huxtable::hux(
    a = c(
      "<div style='border-top:1pt solid; border-bottom:1pt solid;'>Title</div>",
      "x",
      "<div style='border-top:1pt solid red;'><br />Source</div>"
    ),
    add_colnames = FALSE
  ) |>
    huxtable::set_escape_contents(FALSE)
  cells <- docx_cells(tab)
  title <- docx_cell(cells, "Title")
  expect_identical(title$top, "000000")
  expect_identical(title$bottom, "000000")
  expect_identical(docx_cell(cells, "Source")$top, "FF0000")
})
