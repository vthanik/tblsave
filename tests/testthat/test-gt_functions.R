# Every function that gt exports is in one of two lists: `makes`, where a small
# table uses it and the saved file is compared with gt's own HTML, or
# `no_table`, where it makes nothing that can be saved. A function that a new
# gt adds fails the last test until it is put in a list.

small <- function(...) gt::gt(data.frame(k = c("a", "b", "c"), ...))
num <- function() small(x = c(1234.567, -0.004, NA), y = c(0.5, 22, 3))
stubbed <- function() {
  gt::gt(
    data.frame(g = c("A", "A", "B"), k = c("a", "b", "c"), x = c(1, 20, 3)),
    rowname_col = "k",
    groupname_col = "g"
  )
}
full <- function() {
  stubbed() |>
    gt::tab_header("Title", "Subtitle") |>
    gt::tab_spanner("Span", x) |>
    gt::tab_stubhead("Head") |>
    gt::tab_source_note("Source") |>
    gt::tab_footnote("Note", gt::cells_body(x, 1))
}
two <- function() gt::gt_group(num(), stubbed())
red <- function() gt::cell_text(color = "red")
picture <- function() gt::test_image("png")

makes <- list(
  gt = num,
  gt_preview = \() gt::gt_preview(data.frame(x = 1:20)),
  fmt = \() gt::fmt(num(), y, fns = \(v) paste0("<", v, ">")),
  fmt_auto = \() gt::fmt_auto(num()),
  fmt_bins = \() small(x = cut(1:3, 3)) |> gt::fmt_bins(x),
  fmt_bytes = \() gt::fmt_bytes(num(), x),
  fmt_chem = \() small(x = c("H2O", "CO2", "SO4^2-")) |> gt::fmt_chem(x),
  fmt_country = \() small(x = c("US", "DE", "JP")) |> gt::fmt_country(x),
  fmt_currency = \() gt::fmt_currency(num(), x, currency = "EUR"),
  fmt_date = \() {
    small(x = rep("2026-01-31", 3)) |> gt::fmt_date(x, date_style = "yMMMd")
  },
  fmt_datetime = \() {
    small(x = rep("2026-01-31 14:30", 3)) |>
      gt::fmt_datetime(x, date_style = "yMMMd", time_style = "Hm")
  },
  fmt_duration = \() gt::fmt_duration(num(), y, input_units = "hours"),
  fmt_email = \() small(x = rep("a@example.com", 3)) |> gt::fmt_email(x),
  fmt_engineering = \() gt::fmt_engineering(num(), x),
  fmt_flag = \() small(x = c("US", "DE", "JP")) |> gt::fmt_flag(x),
  fmt_fraction = \() gt::fmt_fraction(num(), y),
  fmt_icon = \() small(x = rep("check", 3)) |> gt::fmt_icon(x),
  fmt_image = \() small(x = rep(picture(), 3)) |> gt::fmt_image(x),
  fmt_index = \() small(x = 1:3) |> gt::fmt_index(x),
  fmt_integer = \() gt::fmt_integer(num(), x),
  fmt_markdown = \() {
    small(x = c("**b** and *i*", "x^2^", "`code`")) |> gt::fmt_markdown(x)
  },
  fmt_number = \() gt::fmt_number(num(), x, decimals = 1),
  fmt_number_si = \() gt::fmt_number_si(num(), x),
  fmt_partsper = \() gt::fmt_partsper(num(), y),
  fmt_passthrough = \() gt::fmt_passthrough(num(), y, pattern = "[{x}]"),
  fmt_percent = \() gt::fmt_percent(num(), y),
  fmt_roman = \() small(x = c(4, 9, 14)) |> gt::fmt_roman(x),
  fmt_scientific = \() gt::fmt_scientific(num(), x),
  fmt_spelled_num = \() small(x = 1:3) |> gt::fmt_spelled_num(x),
  fmt_tf = \() {
    small(x = c(TRUE, FALSE, NA)) |> gt::fmt_tf(x, tf_style = "check-mark")
  },
  fmt_time = \() {
    small(x = rep("14:30", 3)) |> gt::fmt_time(x, time_style = "h_m_p")
  },
  fmt_units = \() small(x = rep("m s^-2", 3)) |> gt::fmt_units(x),
  fmt_url = \() small(x = rep("https://example.com", 3)) |> gt::fmt_url(x),
  sub_missing = \() gt::sub_missing(num(), missing_text = "none"),
  sub_zero = \() small(x = c(0, 1, 2)) |> gt::sub_zero(x, zero_text = "nil"),
  sub_small_vals = \() gt::sub_small_vals(num(), y, threshold = 1),
  sub_large_vals = \() gt::sub_large_vals(num(), y, threshold = 10),
  sub_values = \() {
    gt::sub_values(num(), y, values = 22, replacement = "many")
  },
  data_color = \() gt::data_color(num(), y, palette = c("white", "navy")),
  adjust_luminance = \() {
    gt::tab_style(
      num(),
      gt::cell_fill(gt::adjust_luminance("#224466", 1)),
      gt::cells_body(x)
    )
  },
  text_replace = \() {
    gt::text_replace(num(), "a", "alpha", locations = gt::cells_body(k))
  },
  text_case_when = \() gt::text_case_when(num(), x == "a" ~ "first"),
  text_case_match = \() gt::text_case_match(num(), "a" ~ "first"),
  text_transform = \() {
    gt::text_transform(num(), locations = gt::cells_body(k), fn = \(v) {
      paste0(v, "!")
    })
  },
  cols_add = \() gt::cols_add(num(), z = y * 2),
  cols_align = \() gt::cols_align(num(), "left", x),
  cols_align_decimal = \() gt::cols_align_decimal(num(), y),
  cols_hide = \() gt::cols_hide(num(), x),
  cols_unhide = \() gt::cols_unhide(gt::cols_hide(num(), c(x, y)), y),
  cols_label = \() gt::cols_label(num(), x = gt::md("**New** label")),
  cols_label_with = \() gt::cols_label_with(num(), fn = toupper),
  cols_merge = \() gt::cols_merge(num(), c(x, y), pattern = "{1} ({2})"),
  cols_merge_n_pct = \() {
    small(n = c(3, 0, 5), p = c(0.3, 0, 0.5)) |>
      gt::fmt_percent(p, decimals = 1) |>
      gt::cols_merge_n_pct(n, p)
  },
  cols_merge_range = \() gt::cols_merge_range(num(), x, y),
  cols_merge_uncert = \() gt::cols_merge_uncert(num(), x, y),
  cols_move = \() gt::cols_move(num(), k, after = x),
  cols_move_to_start = \() gt::cols_move_to_start(num(), y),
  cols_move_to_end = \() gt::cols_move_to_end(num(), k),
  cols_nanoplot = \() {
    small(x = c("1,3,2", "2,5", "4,1")) |> gt::cols_nanoplot(x)
  },
  nanoplot_options = \() {
    small(x = c("1,3,2", "2,5", "4,1")) |>
      gt::cols_nanoplot(
        x,
        options = gt::nanoplot_options(data_point_radius = 9)
      )
  },
  cols_units = \() gt::cols_units(num(), x = "kg/m^2"),
  cols_width = \() gt::cols_width(num(), k ~ gt::px(150)),
  tab_header = \() gt::tab_header(num(), "Title", gt::html("Sub<br>title")),
  tab_caption = \() gt::tab_caption(num(), "The caption"),
  tab_footnote = full,
  tab_source_note = \() gt::tab_source_note(num(), "Source"),
  tab_spanner = \() gt::tab_spanner(num(), gt::md("*Both*"), c(x, y)),
  tab_spanner_delim = \() {
    small(arm.n = 1:3, arm.p = 4:6) |> gt::tab_spanner_delim(".")
  },
  tab_row_group = \() gt::tab_row_group(num(), "Top rows", rows = 1:2),
  tab_stubhead = full,
  tab_stub_indent = \() gt::tab_stub_indent(stubbed(), 2, indent = 3),
  tab_style = \() gt::tab_style(num(), red(), gt::cells_body(x)),
  tab_style_body = \() gt::tab_style_body(num(), red(), values = 22),
  tab_options = \() gt::tab_options(num(), table.font.size = gt::px(20)),
  tab_info = \() gt::tab_info(num()),
  summary_rows = \() {
    gt::summary_rows(stubbed(), columns = x, fns = list(Sum ~ sum(.)))
  },
  grand_summary_rows = \() {
    gt::grand_summary_rows(stubbed(), columns = x, fns = list(Sum ~ sum(.)))
  },
  summary_columns = \() {
    gt::summary_columns(
      num(),
      columns = c(x, y),
      fns = ~ sum(.),
      new_col_names = "total"
    )
  },
  row_group_order = \() gt::row_group_order(stubbed(), c("B", "A")),
  row_order = \() gt::row_order(stubbed(), -x),
  rows_add = \() gt::rows_add(num(), k = "new", x = 9, y = 9),
  rows_hide = \() gt::rows_hide(num(), 1),
  rows_unhide = \() gt::rows_unhide(gt::rows_hide(num(), 1:2), 2),
  rm_header = \() gt::rm_header(full()),
  rm_stubhead = \() gt::rm_stubhead(full()),
  rm_spanners = \() gt::rm_spanners(full()),
  rm_footnotes = \() gt::rm_footnotes(full()),
  rm_source_notes = \() gt::rm_source_notes(full()),
  rm_caption = \() gt::rm_caption(gt::tab_caption(num(), "The caption")),
  html = \() gt::tab_header(num(), gt::html("A <b>bold</b> title")),
  md = \() gt::tab_header(num(), gt::md("A **bold** title")),
  pct = \() gt::tab_options(num(), table.width = gt::pct(80)),
  px = \() gt::tab_options(num(), table.width = gt::px(400)),
  from_column = \() {
    small(x = c(1.234, 2.345, 3.456), d = c(1, 2, 3)) |>
      gt::fmt_number(x, decimals = gt::from_column("d"))
  },
  currency = \() {
    gt::fmt_currency(num(), y, currency = gt::currency(html = "PTS"))
  },
  unit_conversion = \() {
    gt::fmt_number(
      num(),
      y,
      scale_by = gt::unit_conversion("length.mile", "length.kilometer")
    )
  },
  local_image = \() {
    gt::text_transform(num(), locations = gt::cells_body(k), fn = \(v) {
      gt::local_image(picture())
    })
  },
  test_image = \() {
    gt::tab_header(num(), gt::html(gt::local_image(picture())))
  },
  ggplot_image = NULL,
  web_image = NULL,
  opt_stylize = \() gt::opt_stylize(full(), 3, "blue"),
  opt_footnote_marks = \() gt::opt_footnote_marks(full(), "letters"),
  opt_footnote_spec = \() gt::opt_footnote_spec(full(), "(x)", "(x)"),
  opt_footnote_order = \() gt::opt_footnote_order(full(), "preserve_order"),
  opt_row_striping = \() gt::opt_row_striping(num()),
  opt_align_table_header = \() gt::opt_align_table_header(full(), "left"),
  opt_vertical_padding = \() gt::opt_vertical_padding(num(), 2),
  opt_horizontal_padding = \() gt::opt_horizontal_padding(num(), 2),
  opt_all_caps = \() gt::opt_all_caps(full()),
  opt_table_lines = \() gt::opt_table_lines(num(), "all"),
  opt_table_outline = \() gt::opt_table_outline(num()),
  opt_table_font = \() gt::opt_table_font(num(), "Courier New"),
  opt_css = \() gt::opt_css(num(), "td { color: red !important; }"),
  gt_split = \() gt::gt_split(num(), row_every_n = 2),
  gt_group = two,
  grp_add = \() gt::grp_add(two(), num()),
  grp_clone = \() gt::grp_clone(two(), 1),
  grp_replace = \() gt::grp_replace(two(), num(), .which = 2),
  grp_rm = \() gt::grp_rm(two(), 1),
  grp_options = \() gt::grp_options(two(), table.font.size = gt::px(20)),
  grp_pull = \() gt::grp_pull(two(), 2)
)

no_table <- c(
  # Shiny, other file formats, and values taken out of a table.
  "render_gt",
  "gt_output",
  "gt_update_select",
  "gtsave",
  "as_raw_html",
  "as_latex",
  "as_rtf",
  "as_word",
  "as_gtable",
  "gt_latex_dependencies",
  "extract_body",
  "extract_cells",
  "extract_summary",
  "random_id",
  "escape_latex",
  "latex",
  "css",
  "%>%",
  # Interactive in a browser only: test-read_gt.R saves one as a plain table.
  "opt_interactive",
  # Choose rows, columns, cells, styles or fonts for the functions above.
  "all_of",
  "any_of",
  "contains",
  "ends_with",
  "everything",
  "matches",
  "num_range",
  "one_of",
  "starts_with",
  "vars",
  "where",
  "stub",
  "row_group",
  "cell_text",
  "cell_fill",
  "cell_borders",
  "google_font",
  "default_fonts",
  "system_fonts",
  # The old name of sub_missing().
  "fmt_missing"
)

# The words a reader sees in gt's own HTML, one entry for each cell or note.
html_text <- function(tab) {
  page <- xml2::read_html(as.character(gt::as_raw_html(tab)))
  xml2::xml_remove(xml2::xml_find_all(page, "//style|//svg"))
  for (br in xml2::xml_find_all(page, "//br")) {
    xml2::xml_replace(br, xml2::read_xml("<span> </span>"))
  }
  squash(xml2::xml_text(xml2::xml_find_all(page, "//td|//th|//caption")))
}

# Markup such as MathML may add spaces: compare the characters.
squash <- function(text) {
  text <- gsub("[[:space:]\u00a0\u2007\u2009\u200a\u202f]+", "", text)
  sort(toupper(text[nzchar(text)]))
}

saved_text <- function(tab) {
  squash(
    suppressWarnings(docx_cells(tab), classes = "tblsave_warning_loss")$text
  )
}

test_that("what each gt function prints is in the saved file", {
  skip_on_cran()
  withr::local_options(cli.progress_show_after = Inf)
  for (name in names(Filter(Negate(is.null), makes))) {
    x <- makes[[name]]()
    parts <- if (inherits(x, "gt_group")) {
      lapply(seq_len(nrow(x$gt_tbls)), \(k) .gt_rows(gt::grp_pull(x, k)))
    } else {
      list(x)
    }
    for (tab in parts) {
      expect_identical(saved_text(tab), html_text(tab), label = name)
    }
  }
})

test_that("a picture made by ggplot_image() is in the saved file", {
  skip_on_cran()
  skip_if_not_installed("ggplot2")
  plot <- ggplot2::ggplot(data.frame(a = 1:2), ggplot2::aes(a, a)) +
    ggplot2::geom_point()
  tab <- gt::text_transform(num(), locations = gt::cells_body(k), fn = \(v) {
    gt::ggplot_image(plot, height = 40)
  })
  file <- withr::local_tempfile(fileext = ".docx")
  suppressMessages(tblsave(tab, file))
  expect_true(any(grepl("media/", utils::unzip(file, list = TRUE)$Name)))
})

test_that("a picture from the internet is named in a warning", {
  skip_on_cran()
  tab <- gt::text_transform(num(), locations = gt::cells_body(k), fn = \(v) {
    gt::web_image("https://example.com/a.png")
  })
  expect_warning(as_tabular(tab), "image", class = "tblsave_warning_loss")
})

test_that("no gt function is left out of the lists above", {
  skip_on_cran()
  skip_if(utils::packageVersion("gt") < "1.4.0")
  exports <- getNamespaceExports("gt")
  # `cells_*()` place a style: test-read_gt.R follows each into the file.
  # `vec_fmt_*()` return text, and `info_*()` tables use the functions above.
  exports <- grep(
    "^(cells|vec_fmt|info)_",
    exports,
    value = TRUE,
    invert = TRUE
  )
  expect_setequal(c(names(makes), no_table), exports)
})
