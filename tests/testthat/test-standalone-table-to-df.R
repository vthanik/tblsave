part <- function(df, name) attr(df, name, exact = TRUE)

rich <- function() {
  data <- data.frame(
    soc = c("Cardiac", "Cardiac", "Skin"),
    pt = c("Any", "Angina", "Rash"),
    a = c(1.5, 22.25, 3e-5),
    b = c("p", "q", NA),
    key = 3:1
  )
  gt::gt(data, rowname_col = "pt", groupname_col = "soc") |>
    gt::tab_header("Table 14.1", gt::md("**Safety**")) |>
    gt::tab_stubhead("Term") |>
    gt::cols_hide(key) |>
    gt::cols_label(a = gt::md("**Drug**<br>N = 1,086")) |>
    gt::tab_spanner("Treated (N = 12)", c(a, b)) |>
    gt::tab_spanner("All", c(a, b), level = 2) |>
    gt::fmt_scientific(a, rows = 3) |>
    gt::tab_stub_indent(2, 2) |>
    gt::grand_summary_rows(columns = a, fns = list(Total ~ sum(.))) |>
    gt::tab_footnote("one", gt::cells_body(a, 2)) |>
    gt::tab_footnote("two", gt::cells_body(a, 2)) |>
    gt::tab_footnote("two", gt::cells_column_labels(b)) |>
    gt::tab_source_note("Source: ADAE") |>
    gt::tab_style(
      list(
        gt::cell_fill("yellow"),
        gt::cell_text(color = "red", weight = "bold", decorate = "underline"),
        gt::cell_borders("bottom", "blue", weight = gt::px(2))
      ),
      gt::cells_body(b, 1)
    )
}

test_that("a gt table becomes one row per printed row, headings aside", {
  df <- table_to_df(rich())
  expect_identical(
    names(df),
    c(".row_type", ".group", ".parent", ".indent", "pt", "a", "b")
  )
  expect_identical(df$.row_type, c("body", "body", "body", "grand_summary"))
  expect_identical(df$.group, c("Cardiac", "Cardiac", "Skin", NA))
  expect_identical(df$.parent, c(NA, "Any", NA, NA))
  expect_identical(df$.indent, c(0L, 1L, 0L, 0L))
  expect_identical(
    c(df$pt),
    c("Any", "Angina", "Rash", "Total"),
    ignore_attr = TRUE
  )
  # The marks are not part of the value, and the power stays a power.
  expect_identical(
    as.vector(df$a[1:3]),
    c("1.50", "22.25", "3.00 \u00d7 10^\u22125")
  )
})

test_that("titles, header, N and notes come along", {
  df <- table_to_df(rich())
  expect_identical(part(df, "titles")$text, c("Table 14.1", "Safety"))
  columns <- part(df, "columns")
  expect_identical(columns$label, c("Term", "Drug\nN = 1,086", "b"))
  expect_identical(columns$big_n, c(NA, 1086L, 12L))
  expect_identical(columns$spanner_1[2:3], rep("Treated (N = 12)", 2))
  expect_identical(columns$spanner_2[2:3], rep("All", 2))
  expect_identical(attr(df$a, "label"), "Drug\nN = 1,086")

  notes <- part(df, "footnotes")
  expect_identical(notes$text, c("two", "two", "one", "Source: ADAE"))
  expect_identical(notes$part, c("header", "body", "body", NA))
  expect_identical(notes$column, c("b", "a", "a", NA))
  expect_identical(notes$row[2:3], c(2L, 2L))
  expect_identical(notes$type[[4]], "source_note")
})

test_that("each printed cell keeps its look, and hidden columns stay at hand", {
  df <- table_to_df(rich())
  cells <- part(df, "cells")
  at <- cells$part == "body" & cells$column %in% "b"
  one <- cells[at & cells$row == 1L, ]
  expect_identical(one$color, "#FF0000")
  expect_identical(one$background, "#FFFF00")
  expect_true(one$bold && one$underline)
  expect_match(one$border_bottom, "^2px solid (blue|#0000FF)$")
  two <- cells[at & cells$row == 2L, ]
  expect_false(two$bold || two$underline)
  expect_identical(two$background, "#FFFFFF")
  # Bold from Markdown counts, also in a label with a second line in plain text.
  expect_true(cells$bold[cells$part == "subtitle"])
  expect_identical(cells$text[cells$part == "group"], c("Cardiac", "Skin"))
  expect_identical(cells$row[cells$part == "group"], c(1L, 3L))
  expect_identical(part(df, "source")$key, 3:1)
  expect_true("table_font_size" %in% part(df, "options")$parameter)
})

test_that("a look in pieces is read piece by piece", {
  df <- data.frame(a = 1, b = 2, c = 3) |>
    gt::gt() |>
    gt::cols_label(
      a = gt::md("**One**<br>**two**"),
      b = gt::md("**One**<br>two"),
      c = gt::html("<span style='color:#00F;font-size:50%'>x</span>")
    ) |>
    gt::tab_source_note(gt::html("<span style='font-size:small'>n</span>")) |>
    gt::tab_options(table.font.size = gt::px(20)) |>
    table_to_df()
  cells <- part(df, "cells")
  head <- cells[cells$part == "header", ]
  expect_identical(head$bold, c(TRUE, FALSE, FALSE))
  expect_identical(head$mixed, c(FALSE, TRUE, FALSE))
  expect_identical(head$font_size, c("20px", "20px", "10px"))
  expect_identical(head$color[[3]], "#00F")
  note <- cells[cells$part == "source_note", ]
  expect_identical(c(note$font_size, note$align), c("13px", "left"))
})

test_that("a space between two tags is kept (#8)", {
  df <- data.frame(a = c("n^2^ **y**", "*p* **q**")) |>
    gt::gt() |>
    gt::fmt_markdown(a) |>
    table_to_df()
  expect_identical(c(df$a), c("n^2 y", "p q"))
})

test_that("a hidden header is still read, and a table without rows works", {
  hidden <- gt::tab_options(rich(), column_labels.hidden = TRUE)
  expect_identical(
    part(table_to_df(hidden), "columns"),
    part(table_to_df(rich()), "columns")
  )
  none <- table_to_df(gt::gt(
    data.frame(a = 1, b = 2)[0, ],
    rowname_col = "a"
  ))
  expect_identical(nrow(none), 0L)
  expect_true("no_data" %in% part(none, "cells")$part)
})

test_that("a group in a column of its own fills each of its rows", {
  df <- table_to_df(gt::tab_options(rich(), row_group.as_column = TRUE))
  expect_identical(df$.group, c("Cardiac", "Cardiac", "Skin", NA))
  expect_identical(as.vector(df$soc[1:3]), c("Cardiac", "Cardiac", "Skin"))
  expect_identical(as.vector(df$pt[1:3]), c("Any", "Angina", "Rash"))
})

test_that("a group of tables gives a list, each with its own rows", {
  whole <- gt::gt(data.frame(a = 1:4))
  parts <- table_to_df(gt::gt_split(whole, row_every_n = 2))
  expect_identical(
    lapply(parts, \(d) as.vector(d$a)),
    list(c("1", "2"), c("3", "4"))
  )
  expect_length(table_to_df(list(whole, whole)), 2)
})

test_that("gtsummary and tfrmt tables go through gt", {
  skip_if_not_installed("gtsummary")
  tab <- gtsummary::tbl_summary(gtsummary::trial, by = trt, include = grade)
  df <- table_to_df(tab)
  expect_identical(df$.parent, c(NA, rep("Grade", 3)))
  expect_identical(part(df, "columns")$big_n, c(NA, 98L, 102L))
  skip_if_not_installed("tfrmt")
  plan <- tfrmt::tfrmt(
    label = "l",
    column = "c",
    param = "p",
    value = "v",
    title = "T",
    body_plan = tfrmt::body_plan(tfrmt::frmt_structure(
      group_val = ".default",
      label_val = ".default",
      tfrmt::frmt("xx.x")
    ))
  )
  long <- data.frame(l = c("a", "b"), c = "Drug", p = "mean", v = c(1.25, 10))
  df <- table_to_df(plan, long)
  expect_identical(as.vector(df$Drug), c("1.2", "10.0"))
  expect_identical(part(df, "titles")$text, "T")
})

test_that("rtables keep their counts, nesting and notes", {
  skip_if_not_installed("rtables")
  data <- data.frame(
    arm = factor(rep(c("A", "B"), each = 4)),
    sex = factor(rep(c("F", "M"), 4)),
    age = 21:28
  )
  tab <- rtables::basic_table(
    title = "T",
    main_footer = "end",
    show_colcounts = TRUE
  ) |>
    rtables::split_cols_by("arm") |>
    rtables::split_rows_by("sex") |>
    rtables::analyze("age", mean, format = "xx.x") |>
    rtables::build_table(data)
  rtables::fnotes_at_path(tab, c("sex", "M", "age", "mean")) <- "why"
  df <- table_to_df(tab)
  expect_identical(df$.row_type, rep(c("label", "body"), 2))
  expect_identical(df$.parent, c(NA, "F", NA, "M"))
  expect_identical(as.vector(df$A), c("", "22.0", "", "23.0"))
  expect_identical(part(df, "columns")$label, c("", "A\n(N=4)", "B\n(N=4)"))
  expect_identical(part(df, "columns")$big_n, c(NA, 4L, 4L))
  notes <- part(df, "footnotes")
  expect_identical(notes$text, c("why", "end"))
  expect_identical(notes$row[[1]], 4L)

  skip_if_not_installed("rlistings")
  list <- rlistings::as_listing(data, key_cols = "arm", disp_cols = "age")
  expect_named(table_to_df(list)[5:6], c("arm", "age"))
})

test_that("anything else is refused by name", {
  expect_error(
    table_to_df(data.frame(a = 1)),
    "not an object of class data.frame"
  )
})

test_that("the package exports table_to_df(), and a copied file does not (#14)", {
  expect_true("table_to_df" %in% getNamespaceExports("tblsave"))
  skip_if_not(file.exists(test_path("../../R/standalone-table-to-df.R")))
  file <- readLines(test_path("../../R/standalone-table-to-df.R"))
  expect_false(any(grepl("^#' *@", file)))
})
