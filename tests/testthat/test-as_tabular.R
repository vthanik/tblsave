test_that("text of a table is never run or read as markup", {
  bad <- "{stop('ran')} **b** <b>x</b>"
  data <- stats::setNames(data.frame(bad, bad, bad), c("g", "s", bad))
  tab <- gt::gt(data, rowname_col = "s", groupname_col = "g") |>
    gt::tab_header(bad, bad) |>
    gt::tab_spanner(bad, 3, id = "span") |>
    gt::tab_stubhead(bad) |>
    gt::tab_source_note(bad) |>
    gt::tab_footnote(bad, gt::cells_body(3, 1)) |>
    gt::tab_caption(bad)
  cells <- suppressWarnings(docx_cells(tab))
  cells <- cells[nzchar(cells$text), ]
  # Caption, two titles, stub head, spanner, label, group, stub, body, two notes.
  expect_gte(nrow(cells), 11L)
  expect_true(all(grepl(bad, cells$text, fixed = TRUE)))
  for (ext in c(".rtf", ".pdf")) {
    file <- withr::local_tempfile(fileext = ext)
    if (ext == ".pdf") {
      skip_on_cran()
    }
    expect_no_error(suppressMessages(suppressWarnings(tblsave(tab, file))))
    expect_true(file.exists(file))
  }
})

test_that("tables of the other packages go through gt", {
  skip_if_not_installed("gtsummary", "2.7.0")
  tab <- gtsummary::tbl_summary(
    gtsummary::trial[c("trt", "age")],
    by = "trt",
    missing = "no"
  ) |>
    gtsummary::bold_labels()
  cells <- docx_cells(tab)
  expect_true(docx_cell(cells, "Age")$bold)
  expect_true("46 (37, 60)" %in% cells$text)
})

test_that("tabular tables and data frames pass", {
  spec <- tabular::tabular(data.frame(a = "1"))
  expect_identical(as_tabular(spec), spec)
  expect_true(tabular::is_tabular_spec(as_tabular(data.frame(a = "1"))))
})

test_that("anything else is an error that says what works", {
  expect_error(as_tabular(1), class = "tblsave_error_input")
  expect_snapshot(error = TRUE, as_tabular(1))
  expect_snapshot(
    error = TRUE,
    as_tabular(structure(list(), class = "tfrmt"))
  )
})

test_that("an old or missing package is named", {
  expect_error(.need("nosuchpkg", "1.0", NULL), class = "tblsave_error_input")
  expect_snapshot(error = TRUE, .need("nosuchpkg", "1.0", NULL))
})

test_that("page settings of the session are used and named, styles are not", {
  old <- tabular::set_preset(
    paper_size = "a4",
    font_family = "Courier New",
    colors = list(body = c(text = "#FF0000"))
  )
  withr::defer(tabular::set_preset(old))
  expect_message(
    spec <- as_tabular(gt::gt(data.frame(a = "1"))),
    "paper_size",
    class = "tblsave_message_session"
  )
  expect_identical(spec@preset@paper_size, "a4")
  expect_identical(spec@preset@font_family, "Arial")
  cells <- suppressMessages(docx_cells(gt::gt(data.frame(a = "1"))))
  expect_identical(docx_cell(cells, "1")$color, "333333")
})

test_that("pages can be changed before saving", {
  spec <- as_tabular(gt::gt(utils::head(mtcars))) |>
    tabular::paginate(panels = 2)
  expect_identical(tabular::as_grid(spec)@metadata$total_panels, 2L)
})

test_that("a plot is refused with the way to save it", {
  plot <- structure(list(), class = c("gtable", "gTree", "grob", "gDesc"))
  expect_error(
    as_tabular(plot),
    "tabular::figure",
    class = "tblsave_error_input"
  )
})
