# Every argument of `gt::tab_options()` changes the saved file or is named in
# a warning. What does not belong on paper is listed below with the reason. An
# option that a new gt adds fails until it has a value here or a reason.

# For a web page, Quarto or gt's own LaTeX only.
elsewhere <- "^(ihtml|container|quarto|latex)\\."
no_effect <- c(
  # gt takes them, but its own HTML does not change with them.
  "heading.title.font.weight",
  "heading.subtitle.font.weight",
  # How a browser shares out the width.
  "table.layout",
  # Titles and notes are on every page with or without them.
  "page.header.use_tbl_headings",
  "page.footer.use_tbl_notes"
)

special <- list(
  table.width = "50%",
  table.align = "left",
  table.margin.left = "40px",
  table.margin.right = "40px",
  table.no_data_message = "none",
  table.additional_css = "td{color:#123456 !important}",
  table.font.names = "Courier New",
  table.font.style = "italic",
  heading.align = "right",
  column_labels.hidden = TRUE,
  column_labels.units_pattern = "{1} [{2}]",
  row_group.default_label = "Rest",
  row_group.as_column = TRUE,
  stub.indent_length = "30px",
  stub.separate = FALSE,
  footnotes.marks = "letters",
  footnotes.spec_ref = "(x)",
  footnotes.spec_ftr = "(x)",
  footnotes.multiline = FALSE,
  footnotes.sep = " // ",
  footnotes.order = "marks_first",
  source_notes.multiline = FALSE,
  source_notes.sep = " // ",
  row.striping.include_stub = TRUE,
  row.striping.include_table_body = FALSE,
  page.orientation = "landscape",
  page.numbering = TRUE,
  page.width = "8.27in",
  page.height = "11.69in",
  page.margin.left = "0.5in",
  page.margin.right = "0.5in",
  page.margin.top = "0.5in",
  page.margin.bottom = "0.5in",
  page.header.height = "1in",
  page.footer.height = "1in"
)
by_name <- list(
  color = "#123456",
  "[.]style$" = "dashed",
  "border.*width|lines[.]width" = "9px",
  "font[.]size" = "29px",
  weight = "bold",
  transform = "uppercase",
  padding = "19px"
)

option_value <- function(option) {
  special[[option]] %||%
    Find(
      Negate(is.null),
      Map(
        \(pattern, value) if (grepl(pattern, option)) value,
        names(by_name),
        by_name
      )
    )
}

# A table in which `option` can be seen.
option_base <- function(option) {
  if (option == "table.no_data_message") {
    return(gt::gt(data.frame(x = 1)[0L, , drop = FALSE]))
  }
  if (option == "row_group.default_label") {
    return(gt::tab_row_group(gt::gt(data.frame(x = 1:3)), "One", rows = 1))
  }
  tab <- gt::gt(
    data.frame(
      g = c("aa", "aa", "bb"),
      k = c("a", "b", "c"),
      x = c(1, 20, 3),
      y = c("p", "q", "r")
    ),
    rowname_col = "k",
    groupname_col = "g"
  ) |>
    gt::tab_header("Title", "Subtitle") |>
    gt::tab_spanner("Span", c(x, y)) |>
    gt::tab_stubhead("Head") |>
    gt::tab_source_note("Source") |>
    gt::tab_source_note("Second") |>
    gt::tab_footnote("Note", gt::cells_body(x, 1)) |>
    gt::tab_footnote("Other", gt::cells_body(y, 2)) |>
    gt::tab_footnote("No mark") |>
    gt::summary_rows(
      groups = "aa",
      columns = x,
      fns = list(Sum ~ sum(.))
    ) |>
    gt::grand_summary_rows(columns = x, fns = list(All ~ sum(.))) |>
    gt::opt_row_striping() |>
    gt::cols_units(x = "kg")
  set <- list()
  # A line wins over its neighbours when it is the widest.
  stem <- sub("[.](style|width|color)$", "", option)
  if (stem != option && grepl("border|lines", option)) {
    set <- list("solid", "6px", "#AA0000")
    names(set) <- paste0(stem, c(".style", ".width", ".color"))
  }
  if (option == "table.font.color.light") {
    set$heading.background.color <- "#000000"
    set$table.font.color <- "#333333"
  }
  if (grepl("stub_row_group", option)) {
    set$row_group.as_column <- TRUE
  }
  if (option == "footnotes.sep") {
    set$footnotes.multiline <- FALSE
  }
  if (option == "source_notes.sep") {
    set$source_notes.multiline <- FALSE
  }
  if (option == "stub.indent_length") {
    tab <- gt::tab_stub_indent(tab, 1, 2)
  }
  do.call(gt::tab_options, c(list(tab), set))
}

saved <- function(tab) {
  file <- withr::local_tempfile(fileext = ".docx")
  lost <- character()
  withCallingHandlers(
    suppressMessages(tblsave(tab, file)),
    tblsave_warning_loss = \(w) {
      lost <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  folder <- withr::local_tempdir()
  utils::unzip(file, exdir = folder)
  parts <- list.files(
    file.path(folder, "word"),
    "^(document|header.*|footer.*)[.]xml$",
    full.names = TRUE
  )
  text <- unlist(lapply(parts, readLines, warn = FALSE))
  list(text = paste(text, collapse = ""), lost = lost)
}

test_that("every option of tab_options() reaches the file or is named", {
  skip_on_cran()
  options <- setdiff(names(formals(gt::tab_options)), "data")
  options <- grep(elsewhere, options, value = TRUE, invert = TRUE)
  options <- setdiff(options, no_effect)
  expect_gt(length(options), 150L)
  # gt's own page is upright; the usual page of tabular is not.
  old <- tabular::set_preset(orientation = "portrait")
  on.exit(tabular::set_preset(old))
  # Many options start from the same table, which is saved once.
  files <- new.env()
  saved_base <- \(tab) {
    key <- rlang::hash(list(
      tab[["_data"]],
      tab[["_options"]],
      tab[["_stub_df"]]
    ))
    if (is.null(files[[key]])) {
      files[[key]] <- saved(tab)
    }
    files[[key]]
  }
  result <- vapply(
    options,
    \(option) {
      value <- option_value(option)
      if (is.null(value)) {
        return("has no value in this test")
      }
      before <- option_base(option)
      after <- do.call(
        gt::tab_options,
        c(list(before), stats::setNames(list(value), option))
      )
      before <- saved_base(before)
      after <- saved(after)
      if (after$text == before$text && identical(after$lost, before$lost)) {
        "is lost without a word"
      } else if (value == "#123456" && !grepl("123456", after$text)) {
        "has another colour"
      } else {
        "ok"
      }
    },
    ""
  )
  bad <- result[result != "ok"]
  expect_identical(paste(names(bad), bad), character())
})
