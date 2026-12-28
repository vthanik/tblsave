# Tables from packages that write HTML with style sheets.

demo <- data.frame(term = c("Mean", "Median"), n = c(75.2, 6))

quiet <- function(code) {
  suppressWarnings(code, classes = "tblsave_warning_loss")
}

widths <- function(spec) {
  cols <- tabular::as_grid(spec)@metadata$cols
  unname(vapply(cols, \(c) as.numeric(c@width), 0))
}

# ---- kable ----

test_that("a Markdown kable is read with its caption and alignment", {
  skip_if_not_installed("knitr")
  tab <- knitr::kable(
    data.frame(term = c("**bold**", "a & b"), n = c("1", "2")),
    format = "pipe",
    caption = "Table 1",
    align = "lr"
  )
  spec <- as_tabular(tab)
  expect_identical(spec@titles, "Table 1")
  cells <- docx_cells(tab)
  expect_true(docx_cell(cells, "bold")$bold)
  expect_identical(docx_cell(cells, "a & b")$align, "left")
  expect_identical(docx_cell(cells, "2")$align, "right")
  expect_true(docx_cell(cells, "term")$bold)
})

test_that("a plain HTML kable has thin lines and prints its text only once", {
  skip_if_not_installed("knitr")
  cells <- docx_cells(knitr::kable(demo, format = "html"))
  expect_identical(docx_cell(cells, "term")$bottom, "DDDDDD")
  expect_identical(docx_cell(cells, "75.2")$size, 10.5)
  expect_identical(
    cells$text,
    c("term", "n", "Mean", "75.2", "Median", "6.0")
  )
})

test_that("a LaTeX kable says which format to use", {
  skip_if_not_installed("knitr")
  for (format in c("latex", "simple", "rst")) {
    expect_error(
      as_tabular(knitr::kable(demo, format = format)),
      "format = \"html\"",
      class = "tblsave_error_input"
    )
  }
})

test_that("several kables side by side become several tables", {
  skip_if_not_installed("knitr")
  one <- knitr::kable(demo, format = "html", caption = "First")
  two <- knitr::kable(demo, format = "html", caption = "Second")
  expect_warning(
    specs <- as_tabular(knitr::kables(list(one, two), format = "html")),
    "side by side"
  )
  expect_identical(lapply(specs, \(s) s@titles), list("First", "Second"))
})

# ---- kableExtra ----

test_that("the look of a kableExtra table reaches the file", {
  skip_if_not_installed("kableExtra")
  tab <- kableExtra::kbl(demo, format = "html") |>
    kableExtra::kable_styling(full_width = FALSE) |>
    kableExtra::row_spec(1, bold = TRUE, background = "#D7261E") |>
    kableExtra::column_spec(2, color = "blue", italic = TRUE) |>
    kableExtra::add_indent(2)
  cells <- docx_cells(tab)
  mean <- docx_cell(cells, "Mean")
  expect_true(mean$bold)
  expect_identical(mean$fill, "D7261E")
  number <- docx_cell(cells, "75.2")
  expect_identical(number$color, "0000FF")
  expect_true(number$italic)
  expect_false(docx_cell(cells, "Median")$bold)
  expect_gt(docx_cell(cells, "Median")$indent, mean$indent)
})

test_that("the themes of kableExtra are read from its style sheets", {
  skip_if_not_installed("kableExtra")
  tab <- kableExtra::kbl(demo, format = "html")
  striped <- docx_cells(kableExtra::kable_styling(
    tab,
    c("striped", "bordered")
  ))
  expect_identical(docx_cell(striped, "Mean")$fill, "F9F9F9")
  expect_true(docx_cell(striped, "Median")$fill %in% c(NA, "FFFFFF"))
  expect_identical(docx_cell(striped, "Mean")$left, "DDDDDD")
  classic <- docx_cells(kableExtra::kable_classic(tab))
  expect_identical(docx_cell(classic, "term")$top, "111111")
  expect_identical(docx_cell(classic, "term")$bottom, "111111")
  expect_false(docx_cell(classic, "term")$bold)
  dark <- quiet(docx_cells(kableExtra::kable_material_dark(tab)))
  expect_identical(docx_cell(dark, "Mean")$fill, "363640")
})

test_that("spanners, row groups and notes of kableExtra are kept", {
  skip_if_not_installed("kableExtra")
  tab <- kableExtra::kbl(demo, format = "html") |>
    kableExtra::kable_styling() |>
    kableExtra::add_header_above(c(" " = 1, "Active" = 1)) |>
    kableExtra::pack_rows("Age", 1, 2) |>
    kableExtra::footnote(general = "All patients.", number = "Years.")
  spec <- as_tabular(tab)
  expect_match(
    paste(spec@footnotes, collapse = "|"),
    "Note:.*All patients.*Years"
  )
  cells <- docx_cells(tab)
  expect_identical(docx_cell(cells, "Active")$bottom, "DDDDDD")
  expect_true(docx_cell(cells, "Age")$bold)
  # A note row says it spans "100%" of the columns: the table keeps two.
  expect_identical(ncol(spec@data), 2L)
})

test_that("column widths and merged rows of kableExtra are kept", {
  skip_if_not_installed("kableExtra")
  twice <- data.frame(soc = c("Heart", "Heart"), pt = c("a", "b"))
  tab <- kableExtra::kbl(twice, format = "html") |>
    kableExtra::kable_styling(full_width = FALSE) |>
    kableExtra::column_spec(1, width = "2in") |>
    kableExtra::collapse_rows(1)
  expect_equal(widths(as_tabular(tab))[[1L]], 2, tolerance = 0.01)
  expect_identical(sum(docx_cells(tab)$text == "Heart"), 1L)
})

test_that("what paper cannot show of kableExtra is named", {
  skip_if_not_installed("kableExtra")
  tab <- kableExtra::kbl(demo, format = "html")
  expect_warning(
    as_tabular(kableExtra::kable_styling(tab, "hover")),
    "under the mouse"
  )
  for (side in c("left", "right")) {
    narrow <- kableExtra::kable_styling(
      tab,
      full_width = FALSE,
      position = side
    )
    expect_warning(as_tabular(narrow), paste("table on the", side))
  }
  # A table as wide as the page has no side.
  expect_no_warning(as_tabular(kableExtra::kable_styling(
    tab,
    position = "left"
  )))
  expect_warning(
    as_tabular(kableExtra::scroll_box(tab, width = "100px")),
    "scroll box"
  )
  tip <- kableExtra::cell_spec("x", "html", tooltip = "more")
  tip <- kableExtra::kbl(data.frame(a = tip), "html", escape = FALSE)
  expect_warning(as_tabular(tip), "shows under the mouse")
  expect_no_warning(as_tabular(kableExtra::kable_styling(tab, "striped")))
})

# ---- formattable and xtable: data frames whose look sits in attributes ----

test_that("a formattable is saved with its formats", {
  skip_if_not_installed("formattable")
  tab <- formattable::formattable(
    demo,
    list(
      n = formattable::color_tile("white", "orange"),
      term = formattable::formatter("span", style = "color: green")
    ),
    caption = "Table 2"
  )
  expect_identical(quiet(as_tabular(tab))@titles, "Table 2")
  cells <- quiet(docx_cells(tab))
  expect_identical(docx_cell(cells, "75.2")$fill, "FFA500")
  expect_identical(docx_cell(cells, "Mean")$color, "008000")
})

test_that("a bar behind a number is named, and the number is kept", {
  skip_if_not_installed("formattable")
  tab <- formattable::formattable(
    demo,
    list(n = formattable::color_bar("lightblue", formattable::proportion))
  )
  expect_warning(spec <- as_tabular(tab), "bar behind")
  expect_true("75.2" %in% quiet(docx_cells(tab))$text)
})

test_that("an xtable is saved with its digits, caption, lines and alignment", {
  skip_if_not_installed("xtable")
  tab <- xtable::xtable(demo, caption = "Table 3", digits = 2, align = "lcr")
  expect_identical(as_tabular(tab)@titles, "Table 3")
  cells <- docx_cells(tab)
  expect_identical(docx_cell(cells, "75.20")$align, "right")
  expect_identical(docx_cell(cells, "Mean")$align, "center")
  expect_identical(docx_cell(cells, "term")$top, "000000")
  expect_identical(docx_cell(cells, "term")$bottom, "000000")
  expect_identical(docx_cell(cells, "Median")$bottom, "000000")
  expect_false(docx_cell(cells, "Mean")$bottom %in% "000000")
  expect_false(docx_cell(cells, "Mean")$left %in% "000000")
})

test_that("bars in the alignment and lines from the options of xtable count", {
  skip_if_not_installed("xtable")
  withr::local_options(
    xtable.include.rownames = FALSE,
    xtable.hline.after = c(0, 1, 1)
  )
  tab <- xtable::xtable(demo, align = "|l|l|r|")
  cells <- docx_cells(tab)
  expect_identical(cells$text[1:2], c("term", "n"))
  expect_identical(docx_cell(cells, "Mean")$left, "000000")
  expect_identical(docx_cell(cells, "Mean")$right, "000000")
  expect_identical(docx_cell(cells, "Mean")$bottom, "000000")
  expect_false(docx_cell(cells, "Median")$bottom %in% "000000")
})

# ---- table1, htmlTable, tables ----

test_that("a table1 table is saved with its default and its named styles", {
  skip_if_not_installed("table1")
  data <- data.frame(arm = factor(c("A", "A", "B")), age = c(40, 50, 60))
  tab <- table1::table1(
    ~ age | arm,
    data,
    caption = "T",
    footnote = "A note."
  )
  spec <- as_tabular(tab)
  expect_identical(spec@titles, "T")
  expect_match(spec@footnotes, "A note.")
  cells <- docx_cells(tab)
  expect_true(docx_cell(cells, "age")$bold)
  expect_identical(docx_cell(cells, "Mean (SD)")$align, "left")
  expect_identical(docx_cell(cells, "Mean (SD)")$size, 10)
  # table1 indents the statistics with padding measured in ex.
  rtf <- withr::local_tempfile(fileext = ".rtf")
  tblsave(tab, rtf)
  lines <- paste(readLines(rtf, warn = FALSE), collapse = " ")
  # 2.5ex of 10 pt is 12.5 pt, 250 twips.
  expect_match(lines, "\\\\clpad[lt]250\\b")
  zebra <- table1::table1(
    ~ age | arm,
    data,
    topclass = "Rtable1-zebra Rtable1"
  )
  expect_identical(docx_cell(docx_cells(zebra), "age")$fill, "EEEEEE")
})

test_that("an htmlTable keeps its caption, groups and foot", {
  skip_if_not_installed("htmlTable")
  tab <- htmlTable::htmlTable(
    demo,
    caption = "Table 4",
    tfoot = "A foot.",
    rgroup = "Age",
    n.rgroup = 2,
    cgroup = "All",
    n.cgroup = 2,
    rnames = FALSE
  )
  spec <- as_tabular(tab)
  expect_identical(spec@titles, "Table 4")
  expect_identical(spec@footnotes, "A foot.")
  cells <- docx_cells(tab)
  expect_true(docx_cell(cells, "Age")$bold)
  expect_identical(docx_cell(cells, "All")$bottom, "808080")
})

test_that("a table of the tables package keeps spanners and lines", {
  skip_if_not_installed("tables")
  data <- data.frame(arm = factor(c("A", "A", "B")), age = c(40, 50, 160))
  tab <- tables::tabular(arm ~ age * (mean + max), data = data)
  before <- tables::table_options()
  cells <- docx_cells(tab)
  expect_identical(tables::table_options(), before)
  expect_identical(docx_cell(cells, "A")$align, "left")
  expect_true(all(
    c("age", "mean", "45", "160") %in%
      trimws(cells$text, whitespace = "[\\h\\v\u2007]")
  ))
  expect_identical(docx_cell(cells, "age")$top, "000000")
})

test_that("a piece of HTML with a table in it can be saved", {
  html <- structure(
    paste0(
      "<table border=1><tr><th align=right>a</th></tr>",
      "<tr bgcolor='#FF0000'><td>x</td></tr></table>"
    ),
    class = c("html", "character")
  )
  cells <- docx_cells(html)
  expect_identical(docx_cell(cells, "x")$fill, "FF0000")
  expect_identical(docx_cell(cells, "x")$left, "808080")
  expect_identical(docx_cell(cells, "a")$align, "right")
  none <- structure("<p>text</p>", class = c("html", "character"))
  expect_error(as_tabular(none), "no table", class = "tblsave_error_input")
})

# ---- tinytable ----

test_that("the look of a tinytable reaches the file", {
  skip_if_not_installed("tinytable", "0.20.0")
  tab <- tinytable::tt(
    demo,
    caption = "Table 5",
    notes = list(a = "A note.")
  ) |>
    tinytable::group_tt(j = list(Active = 1:2)) |>
    tinytable::style_tt(
      1,
      2,
      bold = TRUE,
      color = "red",
      background = "yellow",
      line = "tb",
      line_color = "blue"
    ) |>
    tinytable::style_tt(2, 1, strikeout = TRUE, align = "r")
  spec <- as_tabular(tab)
  expect_identical(spec@titles, "Table 5")
  expect_match(spec@footnotes, "A note.")
  cells <- docx_cells(tab)
  number <- docx_cell(cells, "75.2")
  expect_true(number$bold)
  expect_identical(number$color, "FF0000")
  expect_identical(number$fill, "FFFF00")
  expect_identical(number$top, "0000FF")
  expect_identical(number$bottom, "0000FF")
  expect_true(docx_cell(cells, "Median")$strike)
  expect_identical(docx_cell(cells, "Median")$align, "right")
  expect_identical(docx_cell(cells, "Active")$align, "center")
  expect_identical(docx_cell(cells, "term")$bottom, "000000")
})

test_that("a tinytable for Bootstrap keeps its lines and downloads nothing", {
  skip_if_not_installed("tinytable", "0.20.0")
  tab <- tinytable::theme_html(
    tinytable::tt(demo),
    engine = "bootstrap",
    class = "table table-striped"
  )
  cells <- docx_cells(tab)
  expect_identical(docx_cell(cells, "term")$top, "000000")
  expect_identical(docx_cell(cells, "Median")$bottom, "000000")
})

test_that("an interactive tinytable is saved as a plain one, with a warning", {
  skip_if_not_installed("tinytable", "0.20.0")
  tab <- tinytable::theme_html(tinytable::tt(demo), engine = "tabulator")
  expect_warning(spec <- as_tabular(tab), "interactive")
  expect_identical(nrow(spec@data), 2L)
})

test_that("widths, merged cells and groups of a tinytable are kept", {
  skip_if_not_installed("tinytable", "0.20.0")
  tab <- tinytable::tt(demo, width = c(0.25, 0.75)) |>
    tinytable::group_tt(i = list(Age = 1)) |>
    tinytable::style_tt(3, 1, colspan = 2)
  got <- widths(as_tabular(tab))
  expect_equal(got[[2L]] / got[[1L]], 3, tolerance = 0.01)
  cells <- docx_cells(tab)
  expect_identical(sum(cells$text == "Age"), 1L)
  expect_false(any(grepl("^6", cells$text)))
})

test_that("a modelsummary table is saved through tinytable", {
  skip_if_not_installed("modelsummary")
  skip_if_not_installed("tinytable", "0.20.0")
  tab <- modelsummary::datasummary_df(demo, title = "Table 6")
  expect_identical(as_tabular(tab)@titles, "Table 6")
})

test_that("variables of a style sheet are worked out", {
  known <- c("--a" = "var(--b)", "--b" = "4px 0", "--me" = "var(--me)")
  expect_identical(.css_value("padding: var(--a)", known), "padding: 4px 0")
  expect_identical(
    .css_value("var(--no, rgb(1, 2, 3))", known),
    "rgb(1, 2, 3)"
  )
  expect_identical(.css_value("calc(1 * 0.1em) solid", known), "0.1em solid")
  expect_identical(.css_value("calc(9px / 2)", known), "4.5px")
  # A variable that names itself ends, and prints nothing odd.
  expect_type(.css_value("var(--me)", known), "character")
  # A shorthand of two values stands behind one variable.
  expect_identical(
    .css_variables("--a:4px 0;padding:var(--a)", ""),
    paste0(
      "padding-",
      c("top", "right", "bottom", "left"),
      ":",
      c("4px", "0"),
      collapse = ";"
    )
  )
})

test_that("a shadow that draws a line becomes a line", {
  html <- structure(
    "<table><tr><td style='box-shadow: 0px 1.5px'>x</td></tr></table>",
    class = c("html", "character")
  )
  expect_no_warning(cells <- docx_cells(html))
  expect_identical(docx_cell(cells, "x")$bottom, "000000")
})

# ---- great_tables, the Python package ----

as_html <- function(...) {
  structure(paste0(...), class = c("html", "character"))
}

test_that("a box as wide as its cell keeps its line (#10)", {
  box <- "display:inline-block;width:100%;border-bottom:2px solid #D3D3D3"
  html <- as_html(
    "<table><thead><tr><th colspan='2'><span style='",
    box,
    "'>Drug</span></th></tr></thead><tbody><tr><td>1</td><td>2</td></tr>",
    "</tbody></table>"
  )
  expect_no_warning(cells <- docx_cells(html))
  expect_identical(docx_cell(cells, "Drug")$bottom, "D3D3D3")
  # The same box with a colour is a bar, which has no line.
  bar <- sub("border-bottom", "background-color:red;border-bottom", html)
  expect_warning(as_tabular(as_html(bar)), "a bar behind a number")
})

test_that("only a scroll box with a size is named as lost (#10)", {
  table <- "<table><tr><td>x</td></tr></table>"
  open <- "<div style='overflow-x:auto;overflow-y:auto;width:auto;height:auto'>"
  expect_no_warning(as_tabular(as_html(open, table, "</div>")))
  for (size in c("height:200px", "max-height: 20em", "width:50%")) {
    small <- paste0("<div style='overflow:auto;", size, "'>")
    expect_warning(as_tabular(as_html(small, table, "</div>")), "scroll box")
  }
  # A line as high as this does not cut anything off.
  high <- "<div style='overflow:auto;line-height:20px;border-width:2px'>"
  expect_no_warning(as_tabular(as_html(high, table, "</div>")))
})

# ---- tableone ----

test_that("a tableone table is saved as it prints", {
  skip_if_not_installed("tableone")
  data <- data.frame(arm = c("A", "A", "B", "B"), age = c(40, 50, 60, 72))
  tab <- tableone::CreateTableOne("age", strata = "arm", data = data)
  expect_output(cells <- docx_cells(tab), NA)
  expect_true("age (mean (SD))" %in% cells$text)
  expect_true("45.00 (7.07)" %in% cells$text)
})

# ---- not possible ----

test_that("tables that cannot be saved say what to do", {
  widget <- structure(list(), class = c("reactable", "htmlwidget"))
  expect_error(as_tabular(widget), "web page", class = "tblsave_error_input")
  # r2rtf marks a plain data frame; its look must not go in silence.
  attr(demo, "rtf_title") <- "Title"
  expect_warning(as_tabular(demo), "r2rtf", class = "tblsave_warning_loss")
  plan <- structure(list(), class = c("tplyr_table", "environment"))
  expect_error(as_tabular(plan), "build", class = "tblsave_error_input")
})
