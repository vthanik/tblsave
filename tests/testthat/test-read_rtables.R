skip_without_rtables <- function() {
  skip_if_not_installed("rtables", "0.6.17")
  skip_if_not_installed("formatters", "0.5.13")
}

adsl <- function() {
  data.frame(
    ARM = factor(
      rep(c("Placebo", "Active"), each = 6),
      c("Placebo", "Active")
    ),
    SEX = factor(rep(c("F", "M"), 6)),
    SITE = factor(rep(c("S1", "S1", "S2"), 4)),
    AGE = c(61, 72, 55.5, 48, 80, 67, 59, 71, 64, 52, 77, 45.25)
  )
}

# A table that uses every part an rtables object has.
full <- function() {
  layout <- rtables::basic_table(
    title = "Main",
    subtitles = "Sub",
    main_footer = "Foot",
    prov_footer = "prog.R",
    show_colcounts = TRUE
  ) |>
    rtables::split_cols_by("ARM") |>
    rtables::split_cols_by("SEX") |>
    rtables::split_rows_by(
      "SITE",
      split_label = "Site",
      label_pos = "topleft",
      section_div = "-"
    ) |>
    rtables::summarize_row_groups() |>
    rtables::analyze("AGE", \(x) {
      rtables::in_rows(
        "Mean" = rtables::rcell(mean(x), format = "xx.xx", align = "decimal"),
        "Two\nlines" = rtables::rcell("a\nb", align = "right"),
        .row_footnotes = list("Two\nlines" = "A row note")
      )
    })
  rtables::build_table(layout, adsl())
}

test_that("every part of an rtables table is saved", {
  skip_without_rtables()
  spec <- as_tabular(full())
  expect_identical(spec@titles, c("Main", "Sub"))
  expect_identical(spec@footnotes, c("{1} - A row note", "Foot", "prog.R"))

  cells <- docx_cells(full())
  # A spanner is one cell over its columns, with a line below it.
  arm <- docx_cell(cells, "Placebo")
  expect_true(arm$bold)
  expect_identical(arm$align, "center")
  expect_identical(arm$bottom, "000000")
  expect_identical(sum(cells$text == "(N=3)"), 4L)
  expect_identical(docx_cell(cells, "Site")$align, "left")
  # The row that sums up a group is bold and not indented.
  group <- docx_cell(cells, "S1")
  expect_true(group$bold)
  mean <- cells[cells$text == "Mean", ]
  expect_false(any(mean$bold))
  expect_true(all(mean$indent > group$indent))
  # The words of the table, not a rounded or cut copy.
  # (80 + 61) / 2; the reader of the file joins the two lines.
  expect_true(all(c("70.50", "Twolines {1}") %in% cells$text))
  expect_true(all(cells$font %in% c("Arial", NA)))
})

test_that("numbers with decimal alignment line up, others keep their side", {
  skip_without_rtables()
  spec <- as_tabular(full())
  cells <- docx_cells(full())
  mean <- vapply(
    attr(spec@imported$body, "nodes"),
    \(n) isTRUE(n@decimal),
    NA
  )
  expect_true(any(mean))
  expect_identical(unique(cells$align[cells$text == "ab"]), "right")
})

test_that("a divider is a line between groups, not after the last one", {
  skip_without_rtables()
  cells <- docx_cells(full())
  label <- grep("^Two", cells$text)
  expect_length(label, 2L)
  expect_identical(cells$bottom[label[[1L]]], "000000")
  blank <- full()
  rtables::section_div(blank) <- c(NA, NA, " ", NA, NA, NA)
  rows <- docx_cells(blank)
  expect_true(is.na(rows$bottom[grep("^Two", rows$text)[[1L]]]))
  star <- full()
  rtables::section_div(star) <- c(NA, "*", NA, NA, NA, NA)
  expect_warning(as_tabular(star), "divider of `\\*`")
})

test_that("a table with a page for each group becomes several tables", {
  skip_without_rtables()
  layout <- rtables::basic_table(title = "T") |>
    rtables::split_rows_by("SITE", page_by = TRUE) |>
    rtables::analyze("AGE", mean)
  out <- as_tabular(rtables::build_table(layout, adsl()))
  expect_length(out, 2L)
  expect_identical(out[[2L]]@titles, c("T", "SITE: S2"))
})

test_that("a table with only summary rows is saved", {
  # rtables finds no pages in it at all.
  skip_without_rtables()
  layout <- rtables::basic_table() |>
    rtables::summarize_row_groups(
      "AGE",
      format = "xx",
      cfun = \(x, labelstr) {
        rtables::in_rows("All" = rtables::rcell(length(x)))
      }
    )
  tab <- rtables::build_table(layout, adsl())
  expect_length(formatters::do_forced_paginate(tab), 0L)
  expect_true(all(c("All", "12") %in% docx_cells(tab)$text))
})

test_that("text of an rtables table is never markup", {
  skip_without_rtables()
  bad <- "**b** <b>x</b> [a](javascript:x)"
  tab <- rtables::rtable(bad, rtables::rrow(bad, bad))
  cells <- docx_cells(tab)
  expect_identical(sum(cells$text == bad), 3L)
})

test_that("a listing is saved with its key columns and spanners", {
  skip_without_rtables()
  skip_if_not_installed("rlistings", "0.2.13")
  data <- data.frame(
    id = c("01", "01", "02"),
    term = c("Rash", "Cough\nwet", "Fever"),
    grade = c(1, 2, NA)
  )
  listing <- rlistings::as_listing(
    data,
    key_cols = "id",
    main_title = "Listing 1",
    main_footer = "Foot"
  )
  spec <- as_tabular(listing)
  expect_identical(spec@titles, "Listing 1")
  expect_identical(spec@footnotes, "Foot")
  cells <- docx_cells(listing)
  # A repeated key prints once.
  expect_identical(sum(cells$text == "01"), 1L)
  expect_true(all(c("id", "Rash", "Fever", "NA") %in% cells$text))
  expect_true(docx_cell(cells, "id")$bold)
  expect_false(docx_cell(cells, "02")$bold)
  # A list with one listing per value goes into one file.
  parts <- rlistings::split_into_pages_by_var(listing, "id")
  expect_true(all(c("id: 01", "id: 02") %in% docx_cells(parts)$text))
})

# Six rows of data in two groups, printed on a page for each group.
paged <- function(..., data = NULL) {
  data <- data %||%
    data.frame(
      G = factor(rep(c("a", "b"), each = 3)),
      H = factor(rep(c("p", "q", "p"), 2)),
      v = 1:6
    )
  layout <- Reduce(\(l, step) step(l), list(...), rtables::basic_table())
  rtables::build_table(layout, data)
}
by_page <- function(var, ...) {
  \(l) rtables::split_rows_by(l, var, page_by = TRUE, ...)
}
# The text of each row, page by page.
page_rows <- function(tab) {
  specs <- as_tabular(tab)
  if (tabular::is_tabular_spec(specs)) {
    specs <- list(specs)
  }
  lapply(specs, \(s) trimws(do.call(paste, unname(as.list(s@data)))))
}

test_that("a split after a split with pages is saved once and in full", {
  skip_without_rtables()
  tab <- paged(
    by_page("G"),
    \(l) rtables::analyze(l, "v", sum),
    \(l) rtables::split_rows_by(l, "H", nested = FALSE),
    \(l) rtables::analyze(l, "v", max)
  )
  expect_identical(
    page_rows(tab),
    list("sum 6", "sum 15", c("p", "max 6", "q", "max 5"))
  )
})

test_that("summary rows above a split with pages are saved", {
  skip_without_rtables()
  sum_up <- \(l) rtables::summarize_row_groups(l)
  tab <- paged(
    sum_up,
    by_page("G"),
    sum_up,
    by_page("H"),
    \(l) rtables::analyze(l, "v", sum)
  )
  out <- page_rows(tab)
  expect_identical(out[1:3], list("6 (100.0%)", "a 3 (50.0%)", "sum 4"))
  expect_length(out, 7L)
  specs <- as_tabular(tab)
  expect_identical(specs[[3L]]@titles, c("G: a", "H: p"))
  expect_identical(specs[[7L]]@titles, c("G: b", "H: q"))
})

test_that("a split with pages in another adds no page with only a label", {
  skip_without_rtables()
  tab <- paged(by_page("G"), by_page("H"), \(l) rtables::analyze(l, "v", sum))
  expect_identical(
    page_rows(tab),
    list("sum 4", "sum 2", "sum 10", "sum 5")
  )
})

test_that("a group without rows keeps its label", {
  skip_without_rtables()
  data <- data.frame(G = factor(c("a", "b"), c("a", "b", "c")), v = 1:2)
  tab <- paged(by_page("G"), \(l) rtables::analyze(l, "v", mean), data = data)
  out <- page_rows(rtables::trim_rows(tab))
  expect_identical(out, list("mean 1", "mean 2", "c"))
})

test_that("a note on a page label is saved, and only on its page", {
  skip_without_rtables()
  tab <- paged(by_page("G"), \(l) rtables::analyze(l, "v", sum))
  rtables::fnotes_at_path(tab, rowpath = c("G", "a")) <- "note"
  rtables::fnotes_at_path(tab, c("G", "b", "v", "sum"), NULL) <- "other"
  specs <- as_tabular(tab)
  expect_identical(page_rows(tab)[[1L]], c("a {1}", "sum 6"))
  expect_identical(specs[[1L]]@footnotes, "{1} - note")
  expect_identical(specs[[2L]]@footnotes, "{2} - other")
})

test_that("a note that two pages share is on both", {
  skip_without_rtables()
  tab <- paged(by_page("G"), \(l) {
    rtables::analyze(l, "v", \(x) {
      rtables::in_rows(n = sum(x), .row_footnotes = list(n = "both"))
    })
  })
  notes <- vapply(as_tabular(tab), \(s) s@footnotes, "")
  expect_identical(notes, rep("{1} - both", 2L))
})

test_that("a space below the header is kept on every page", {
  skip_without_rtables()
  tab <- paged(by_page("G"), \(l) rtables::analyze(l, "v", sum))
  rtables::header_section_div(tab) <- " "
  space <- vapply(
    as_tabular(tab),
    \(s) {
      nodes <- attr(s@imported$header, "nodes")
      any(vapply(nodes, \(n) identical(n@padding_bottom, 10), NA))
    },
    NA
  )
  expect_identical(space, c(TRUE, TRUE))
})

test_that("notes with symbols are in the order that rtables prints", {
  skip_without_rtables()
  tab <- paged(\(l) {
    rtables::analyze(l, "v", \(x) rtables::in_rows(a = 1, b = 2, c = 3))
  })
  note <- rtables::RefFootnote
  rtables::fnotes_at_path(tab, c("v", "a")) <- note("first", symbol = "b")
  rtables::fnotes_at_path(tab, c("v", "b")) <- note("second", symbol = "a")
  rtables::fnotes_at_path(tab, c("v", "c")) <- note("third")
  printed <- strsplit(formatters::toString(tab), "\n")[[1L]]
  expect_identical(
    as_tabular(tab)@footnotes,
    grep("^\\{.*\\} - ", printed, value = TRUE)
  )
})

test_that("blank lines inside titles and footers are kept", {
  skip_without_rtables()
  tab <- paged(\(l) rtables::analyze(l, "v", mean))
  formatters::main_title(tab) <- "T"
  formatters::subtitles(tab) <- c("s1", "", "s3")
  formatters::main_footer(tab) <- c("f1", "", "f3")
  spec <- as_tabular(tab)
  expect_identical(spec@titles, c("T", "s1", "", "s3"))
  expect_identical(spec@footnotes, c("f1", "", "f3"))
})

test_that("layout settings that cannot be kept are named", {
  skip_without_rtables()
  tab <- paged(\(l) rtables::analyze(l, "v", mean))
  inset <- tab
  formatters::table_inset(inset) <- 3L
  expect_warning(as_tabular(inset), "inset", class = "tblsave_warning_loss")
  star <- tab
  rtables::horizontal_sep(star) <- "*"
  expect_warning(as_tabular(star), "`\\*`", class = "tblsave_warning_loss")
  double <- tab
  rtables::header_section_div(double) <- "="
  expect_warning(
    as_tabular(double),
    "second line",
    class = "tblsave_warning_loss"
  )
  expect_no_warning(as_tabular(tab))
})

test_that("a listing with one column is saved", {
  skip_without_rtables()
  skip_if_not_installed("rlistings", "0.2.13")
  one <- rlistings::as_listing(data.frame(k = c("a", "b")), key_cols = "k")
  expect_true(all(c("k", "a", "b") %in% docx_cells(one)$text))
})
