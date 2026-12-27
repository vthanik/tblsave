base <- function() {
  data.frame(
    g = c("A", "A", "B"),
    s = c("r1", "r2", "r3"),
    x = c(1.5, 22.25, -3),
    y = c("p", "q", "r")
  )
}

test_that("every style gt holds for a cell reaches that cell", {
  look <- function(...) gt::cell_text(...)
  tab <- gt::gt(base()[-1], rowname_col = "s") |>
    gt::tab_header("Head", "Sub") |>
    gt::tab_spanner("Span", c(x, y)) |>
    gt::tab_source_note("Src") |>
    gt::tab_style(
      list(
        look(
          color = "red",
          weight = "bold",
          style = "italic",
          decorate = "underline",
          size = gt::px(20),
          font = "Courier New",
          align = "right"
        ),
        gt::cell_fill("yellow"),
        gt::cell_borders("all", "blue", weight = gt::px(2))
      ),
      gt::cells_body(y, 2)
    ) |>
    gt::tab_style(look(color = "green"), gt::cells_stub(1)) |>
    gt::tab_style(look(color = "navy"), gt::cells_column_labels(x)) |>
    gt::tab_style(look(color = "purple"), gt::cells_column_spanners()) |>
    gt::tab_style(look(color = "maroon"), gt::cells_title("title")) |>
    gt::tab_style(look(color = "teal"), gt::cells_title("subtitle")) |>
    gt::tab_style(look(decorate = "line-through"), gt::cells_source_notes())
  cells <- docx_cells(tab)

  # What gt itself has on record, against what is in the file.
  held <- tab[["_styles"]]
  text <- c(
    data = "q",
    stub = "r1",
    columns_columns = "x",
    columns_groups = "Span",
    title = "Head",
    subtitle = "Sub",
    source_notes = "Src"
  )
  expect_setequal(held$locname, names(text))
  for (k in seq_len(nrow(held))) {
    want <- held$styles[[k]]$cell_text
    cell <- docx_cell(cells, text[[held$locname[[k]]]])
    if (!is.null(want$color)) {
      hex <- sprintf("%06X", sum(grDevices::col2rgb(want$color) * 256^(2:0)))
      expect_identical(cell$color, hex, label = held$locname[[k]])
    }
  }
  q <- docx_cell(cells, "q")
  expect_true(q$bold && q$italic && q$underline)
  expect_identical(
    c(q$size, q$font, q$align, q$fill),
    c("15", "Courier New", "right", "FFFF00")
  )
  expect_identical(c(q$top, q$right, q$bottom, q$left), rep("0000FF", 4))
  expect_true(docx_cell(cells, "Src")$strike)
  expect_false(docx_cell(cells, "r1")$bold)
})

test_that("hidden rows stay hidden and groups keep their styles", {
  tab <- gt::gt(base(), rowname_col = "s", groupname_col = "g") |>
    gt::rows_hide(2) |>
    gt::tab_style(gt::cell_fill("#112233"), gt::cells_row_groups("B")) |>
    gt::tab_style(gt::cell_text(color = "#445566"), gt::cells_body(y, 3))
  cells <- docx_cells(tab)
  expect_false("r2" %in% cells$text)
  expect_identical(docx_cell(cells, "B")$fill, "112233")
  expect_identical(docx_cell(cells, "r")$color, "445566")
})

test_that("summary rows and stripes are kept", {
  tab <- gt::gt(base()[c("s", "x")], rowname_col = "s") |>
    gt::grand_summary_rows(columns = x, fns = list(All ~ sum(.))) |>
    gt::tab_style(gt::cell_fill("#ABCDEF"), gt::cells_grand_summary()) |>
    gt::opt_row_striping() |>
    gt::tab_options(row.striping.background_color = "#EEEEEE")
  cells <- docx_cells(tab)
  expect_identical(docx_cell(cells, "20.75")$fill, "ABCDEF")
  expect_identical(docx_cell(cells, "22.25")$fill, "EEEEEE")
})

test_that("gt page options are used where they differ from its defaults", {
  tab <- gt::gt(base())
  expect_length(.gt_page(.gt_options(tab))$settings, 0L)
  tab <- gt::tab_options(
    tab,
    page.orientation = "landscape",
    page.numbering = TRUE,
    page.margin.left = "0.5in",
    page.width = "8.27in",
    page.height = "11.69in"
  )
  page <- .gt_page(.gt_options(tab))
  expect_identical(page$settings$orientation, "landscape")
  expect_identical(page$settings$paper_size, "a4")
  expect_equal(page$settings$margins, c(1, 1, 1, 0.5))
  expect_named(page$settings$pagehead, "right")
  expect_equal(page$width, 11.69)
  odd <- gt::tab_options(tab, page.width = "5in")
  expect_match(
    .collect(.gt_page(.gt_options(odd)))$losses$what,
    "standard paper"
  )
})

test_that("column widths and a full-width table are kept", {
  widths <- \(tab) {
    vapply(as_tabular(tab)@cols, \(col) as.numeric(col@width), 1)
  }
  tab <- gt::gt(base()[c("s", "x")])
  got <- widths(gt::cols_width(tab, s ~ gt::px(192), x ~ gt::px(96)))
  expect_equal(unname(got), c(2, 1))
  half <- gt::cols_width(tab, s ~ gt::pct(25), x ~ gt::pct(75)) |>
    gt::tab_options(table.width = gt::px(384))
  expect_equal(unname(widths(half)), c(1, 3))
  full <- gt::tab_options(tab, table.width = gt::pct(100))
  expect_identical(as_tabular(full)@preset@width_mode, "window")
})

test_that("a table width without column widths is kept", {
  total <- \(tab) {
    sum(vapply(as_tabular(tab)@cols, \(col) as.numeric(col@width), 1))
  }
  tab <- gt::gt(base()[c("s", "x")])
  px <- gt::tab_options(tab, table.width = gt::px(384))
  expect_equal(total(px), 4, tolerance = 0.01)
  pct <- gt::tab_options(tab, table.width = gt::pct(50))
  expect_equal(total(pct), 3.25, tolerance = 0.01)
})

test_that("the place of the table and its page bands are named", {
  tab <- gt::gt(base())
  lost <- \(...) {
    .collect(.to_tabular(gt::tab_options(tab, ...), NULL))$losses$what
  }
  expect_length(lost(table.align = "center"), 0L)
  expect_match(lost(table.align = "right"), "right of the page")
  expect_match(lost(table.margin.left = "0px"), "left of the page")
  expect_match(lost(table.margin.left = "20px"), "margin")
  expect_match(lost(page.header.height = "1in"), "height of the page header")
  expect_match(lost(page.footer.height = "1in"), "height of the page footer")
})

test_that("an interactive table is saved as a plain one, and said", {
  tab <- gt::opt_interactive(gt::gt(base()))
  expect_warning(
    spec <- as_tabular(tab),
    "interactive",
    class = "tblsave_warning_loss"
  )
  expect_identical(nrow(spec@data), 3L)
})

test_that("a gt group gives each of its tables", {
  group <- gt::gt_group(gt::gt(base()), gt::gt(base()[1:2, ]))
  specs <- as_tabular(group)
  expect_identical(vapply(specs, \(s) nrow(s@data), 1L), 3:2)
})

test_that("a space between two marks is kept", {
  tab <- gt::gt(data.frame(a = "x^2^ **b** *c*")) |> gt::fmt_markdown()
  expect_true("x2 b c" %in% docx_cells(tab)$text)
})

test_that("a table without rows keeps its title, header and notes", {
  none <- gt::gt(base()[0, c("s", "x")]) |>
    gt::tab_header("Head") |>
    gt::tab_source_note("Src")
  all_hidden <- gt::gt(base()[c("s", "x")]) |>
    gt::rows_hide(gt::everything()) |>
    gt::tab_header("Head") |>
    gt::tab_source_note("Src")
  for (tab in list(none, all_hidden)) {
    cells <- docx_cells(tab)
    expect_true(all(c("Head", "s", "x", "Src") %in% cells$text))
    # gt puts this cell outside any row of its page.
    expect_true(docx_cell(cells, "Table has no data")$italic)
  }
})

test_that("lines above the title are saved, which gt has in RTF only", {
  tab <- gt::gt(data.frame(a = 1)) |>
    gt::tab_header("Title", "Subtitle", preheader = c("Table 1", "Safety"))
  text <- docx_cells(tab)$text
  expect_identical(
    intersect(text, c("Table 1", "Safety", "Title", "Subtitle")),
    c("Table 1", "Safety", "Title", "Subtitle")
  )
})

test_that("each table of gt_split() has its own rows", {
  tab <- gt::gt(data.frame(k = letters[1:5], x = 1:5 + 0.123)) |>
    gt::fmt_number(x, decimals = 1) |>
    gt::tab_style(gt::cell_text(color = "#FF0001"), gt::cells_body(x, 4))
  body <- lapply(
    as_tabular(gt::gt_split(tab, row_every_n = 2)),
    \(s) trimws(paste(s@data[[1L]], s@data[[2L]]))
  )
  expect_identical(
    body,
    list(c("a 1.1", "b 2.1"), c("c 3.1", "d 4.1"), "e 5.1")
  )
  second <- docx_cells(gt::grp_pull(gt::gt_split(tab, row_every_n = 2), 2))
  expect_identical(docx_cell(second, "4.1")$color, "FF0001")
  expect_false(docx_cell(second, "3.1")$color %in% "FF0001")
})

test_that("an indent in percent is a share of the column width", {
  skip_if_not_installed("gt", "1.4.0")
  tab <- gt::gt(data.frame(x = c("Censored", "Cut off"), y = 1:2)) |>
    gt::tab_style(
      gt::cell_text(indent = gt::pct(10)),
      gt::cells_body(x, 2)
    ) |>
    gt::cols_width(x ~ gt::px(192), y ~ gt::px(96))
  expect_no_warning(spec <- as_tabular(tab))
  look <- tabular::as_grid(spec)@pages[[1L]]$cells_style
  left <- \(row) attr(look, "nodes")[[unclass(look)[row, 1L]]]@padding_left
  # 10% of 2 inches.
  expect_equal(left(2L) - left(1L), 14.4, tolerance = 0.01)

  # A note is as wide as the table: 10% of 3 inches.
  note <- gt::tab_source_note(tab, "Note")
  indent <- \(x) docx_cell(docx_cells(x), "Note")$indent / 20
  moved <- gt::tab_style(
    note,
    gt::cell_text(indent = gt::pct(10)),
    gt::cells_source_notes()
  )
  expect_equal(indent(moved) - indent(note), 21.6, tolerance = 0.05)
})

test_that("a gt group without a label is a thin row", {
  skip_if_not_installed("gt", "1.4.0")
  tab <- gt::gt(
    data.frame(g = c("", "", "Group"), x = c("a", "b", "c")),
    groupname_col = "g"
  )
  cells <- tabular::as_grid(as_tabular(tab))@pages[[1L]]
  size <- \(row) {
    look <- cells$cells_style
    attr(look, "nodes")[[unclass(look)[row, 1L]]]@font_size
  }
  expect_identical(cells$cells_text[[1L, 1L]], "")
  expect_equal(size(1L), 1)
  expect_equal(size(4L), 12)
})

test_that("a gtExtras table keeps its bars, dots and theme (#3)", {
  skip_if_not_installed("gtExtras")
  skip_if_not_installed("rsvg")
  data <- data.frame(arm = c("Low", "High"), n = c(40, 60), pct = c(48, 63))
  x <- gt::gt(data) |>
    gtExtras::gt_theme_guardian() |>
    gtExtras::gt_plt_bar_pct(pct, scaled = TRUE, fill = "#0000FF") |>
    gtExtras::gt_color_box(n, domain = c(0, 100), palette = c("white", "red"))
  expect_warning(
    file <- tblsave(x, withr::local_tempfile(fileext = ".docx")),
    class = "tblsave_warning_loss"
  )
  parts <- utils::unzip(file, list = TRUE)$Name
  # A bar for each arm and a box for each number.
  expect_length(grep("^word/media/", parts), 4L)
  expect_identical(read_tables(file)[[1]][[1]], c("Low", "High"))
})
