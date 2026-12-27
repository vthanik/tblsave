#' Save a table as RTF, DOCX or PDF, with its look kept
#'
#' Give it a file name and the table you made with gt, gtsummary, tfrmt,
#' rtables, rlistings, flextable, huxtable, kable, kableExtra, tinytable and
#' others; [`as_tabular()`] has the full list.
#' Colours, borders, fonts, merged cells, alignment, spanning headers and
#' notes are saved as they are. Each package's own colours reach the page.
#'
#' @details
#'
#' **Nothing is lost in silence.** A warning names everything that paper
#' cannot show, such as an interactive table, and everything that is close
#' but not the same.
#'
#' **A wide table is made to fit.** Paper does not scroll, so a table wider
#' than the page is made smaller. If its text would fall below 8 points, the
#' columns are split over pages instead, with the first column on each. The
#' warning says which. `orientation = "landscape"` gives more room, and
#' [`as_tabular()`] keeps the full size, for you to split with
#' [`tabular::paginate()`].
#'
#' **PDF files** are made by Typst, or by LaTeX when Typst is not installed.
#' See [`tabular::check_setup()`].
#'
#' @param x *What to save.* `<table | list>: required`. One table, or a list
#'   that may mix tables of different packages with [`tabular::tabular()`]
#'   tables and [`tabular::figure()`] pages. A list becomes one file.
#'
#' @param file *Where to save it.* `<character(1)>: required`. The ending
#'   decides the format: `.rtf`, `.docx` or `.pdf`.
#'
#' @param orientation *Turn the page.* `<character(1)> | NULL`. `"portrait"` or
#'   `"landscape"`, for every table in `x`. `NULL` keeps what the table asks
#'   for.
#'
#' @param strict *Refuse to save a table that would lose something.*
#'   `<logical(1)>: default FALSE`. `TRUE` turns the warning into an error and
#'   writes no file.
#'
#' @return *The path of the file, invisibly.*
#'
#' @examples
#' # ---- Example 1: A gt table with a red cell, saved for Word ----
#' #
#' # gt's own RTF writer drops the colour and the underline; here both stay.
#' demo <- tabular::cdisc_saf_demo[1:4, ]
#' demography <- demo |>
#'   gt::gt(rowname_col = "stat_label", groupname_col = "variable") |>
#'   gt::tab_header("Table 14.1.1", "Demographics, Safety Population") |>
#'   gt::tab_spanner("Active", c("drug_50", "drug_100")) |>
#'   gt::tab_style(
#'     gt::cell_text(color = "red", decorate = "underline"),
#'     gt::cells_body("drug_100", rows = 2)
#'   )
#' file <- tempfile(fileext = ".rtf")
#' tblsave(demography, file)
#'
#' # ---- Example 2: Two tables in one landscape file ----
#' #
#' # Each table starts on a new page, and page numbers run through the file.
#' counts <- gt::gt(tabular::cdisc_saf_n)
#' file <- tempfile(fileext = ".docx")
#' tblsave(list(demography, counts), file, orientation = "landscape")
#'
#' @seealso [`as_tabular()`] to change the pages before you save.
#'
#' @export
tblsave <- function(x, file, orientation = NULL, strict = FALSE) {
  call <- rlang::current_env()
  if (!rlang::is_string(file) || !nzchar(file)) {
    cli::cli_abort(
      "{.arg file} must be one file name.",
      class = "tblsave_error_input",
      call = call
    )
  }
  if (!rlang::is_bool(strict)) {
    cli::cli_abort(
      "{.arg strict} must be TRUE or FALSE.",
      class = "tblsave_error_input",
      call = call
    )
  }
  if (!is.null(orientation)) {
    orientation <- rlang::arg_match0(
      orientation,
      c("portrait", "landscape"),
      error_call = call
    )
  }
  many <- rlang::is_bare_list(x)
  if (many && length(x) == 0L) {
    cli::cli_abort(
      "{.arg x} is an empty list.",
      class = "tblsave_error_input",
      call = call
    )
  }
  out <- .collect(
    if (many) lapply(x, .to_tabular, call = call) else .to_tabular(x, call),
    fit = TRUE,
    orientation = orientation
  )
  .report_losses(out$losses, strict, call)
  tables <- out$value
  if (rlang::is_bare_list(tables)) {
    # A gt group inside a list adds its own tables in place.
    tables <- unlist(
      lapply(tables, \(t) if (rlang::is_bare_list(t)) t else list(t)),
      recursive = FALSE
    )
  } else {
    tables <- list(tables)
  }
  if (!is.null(orientation)) {
    tables <- lapply(tables, \(t) {
      tabular::preset(t, orientation = orientation)
    })
  }
  .report_session(tables)
  tabular::emit(if (length(tables) == 1L) tables[[1L]] else tables, file)
  invisible(file)
}
