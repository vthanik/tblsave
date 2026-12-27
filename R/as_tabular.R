#' Turn a finished table into a tabular table
#'
#' Read a table made with another package, with its text, colours, borders,
#' fonts, merged cells and notes. [`tblsave()`] does this for you; call
#' `as_tabular()` when you want to change the pages before you save.
#'
#' @details
#'
#' **What you can add.** [`tabular::paginate()`], [`tabular::preset()`] and
#' [`tabular::footnote()`] work on the result. Then save it with
#' [`tabular::emit()`]. The table's own look is kept: styles from
#' [`tabular::set_preset()`] are not used.
#'
#' **Page settings.** Paper, orientation, margins and page bands come from the
#' table where it sets them, then from [`tabular::set_preset()`], then from
#' the defaults of tabular. A message names what came from your session.
#'
#' **Fonts.** A table that asks for "the system's own font", as gt does by
#' default, is saved in Arial, because a file has no system font.
#'
#' **Default looks.** rtables and rlistings objects hold no fonts or colours.
#' They are saved in Arial 9 with bold headers and thin lines. A huxtable
#' without a font is saved in Arial too.
#'
#' **kable.** A table made with `format = "html"` or as Markdown is read. A
#' plain kable gets thin grey lines, and one with kableExtra themes gets the
#' colours and lines of kableExtra's own style sheets.
#'
#' **xtable.** The lines are those of its LaTeX tables: above and below the
#' heading, and below the last row. `options(xtable.hline.after = )` and bars
#' in `align` are followed.
#'
#' **HTML.** Tables of tinytable, modelsummary, table1, htmlTable, formattable
#' and tables are read from the HTML they write, and so is a table in
#' `htmltools::HTML()`. Nothing is downloaded, so a style sheet or picture on
#' the internet has no effect.
#'
#' **Column widths.** A set width grows when a word does not fit in it.
#'
#' **Spanning headers.** The lines under two neighbours touch. gt leaves a
#' small gap between them.
#'
#' @param x *The table.* `<table>: required`. A table made
#'   with gt, gtsummary, tfrmt, rtables, rlistings, flextable, huxtable, kable,
#'   kableExtra, tinytable, modelsummary, table1, formattable, xtable,
#'   htmlTable, tables or tableone. A gt group, or an rtables table
#'   with `page_by` splits, gives a list of tables.
#'   A data frame is passed to [`tabular::tabular()`].
#'
#' @return *A `tabular_spec`, or a list of them.* Pass it to [`tabular::emit()`].
#'
#' @examples
#' # ---- Example 1: Split a wide gt table over two sets of columns ----
#' #
#' # The first column repeats on both pages, and the fill of the title row is
#' # kept.
#' demo <- tabular::cdisc_saf_demo[1:4, ]
#' demo |>
#'   gt::gt(rowname_col = "stat_label", groupname_col = "variable") |>
#'   gt::tab_header("Table 14.1.1 Demographics") |>
#'   gt::tab_style(gt::cell_fill("#EEF3F8"), gt::cells_title()) |>
#'   as_tabular() |>
#'   tabular::paginate(panels = 2)
#'
#' @seealso [`tblsave()`] to read and save in one step.
#'
#' @export
as_tabular <- function(x) {
  call <- rlang::current_env()
  out <- .collect(.to_tabular(x, call))
  .report_losses(out$losses, strict = FALSE, call = call)
  .report_session(out$value)
  out$value
}

# Read one object. A method returns a spec, a figure, or a list of them.
.to_tabular <- function(x, call) UseMethod(".to_tabular")

#' @export
.to_tabular.default <- function(x, call) {
  if (inherits(x, c("tabular::tabular_spec", "tabular::figure_spec"))) {
    return(x)
  }
  hint <- if (inherits(x, "tfrmt")) {
    "This is a table plan without data: use {.code tfrmt::print_to_gt(x, data)} first."
  } else if (inherits(x, "tplyr_table")) {
    "This is a table plan: use {.code Tplyr::build(x)} first."
  } else if (inherits(x, "htmlwidget")) {
    "It is an interactive web page. Give the data to {.fn gt::gt} instead."
  } else if (inherits(x, c("ggplot", "grob", "recordedplot"))) {
    "It is a plot: use {.code tabular::figure(x)} first."
  } else {
    paste(
      "Tables from gt, gtsummary, tfrmt, rtables, rlistings, flextable,",
      "huxtable, kable, kableExtra, tinytable, modelsummary, table1,",
      "formattable, xtable, htmlTable, tables and tableone are",
      "supported, and data frames."
    )
  }
  cli::cli_abort(
    c(
      "{.arg x} is not a table that can be saved.",
      "x" = "You supplied {.obj_type_friendly {x}}.",
      "i" = hint
    ),
    class = "tblsave_error_input",
    call = call
  )
}

#' @export
.to_tabular.data.frame <- function(x, call) {
  # r2rtf keeps its look in attributes of a plain data frame.
  if (any(startsWith(names(attributes(x)), "rtf_"))) {
    .lose(
      "dropped",
      "the look set with r2rtf; its own `write_rtf()` keeps it"
    )
  }
  spec <- tabular::tabular(x)
  if (!is.null(the$orientation)) {
    spec <- tabular::preset(spec, orientation = the$orientation)
  }
  page <- suppressWarnings(
    tabular::as_grid(spec)@metadata$preset,
    classes = "tabular_warning_layout"
  )
  size <- page@font_size
  .fit_scaled(
    \(scale) {
      if (scale == 1) {
        return(spec)
      }
      tabular::preset(spec, font_size = round(size * scale, 2))
    },
    size
  )
}

#' @export
.to_tabular.gtsummary <- function(x, call) {
  .need("gtsummary", "2.7.0", call)
  .to_tabular(gtsummary::as_gt(x), call)
}

.need <- function(package, version, call) {
  if (!rlang::is_installed(package, version = version)) {
    cli::cli_abort(
      c(
        "Saving this table needs {.pkg {package}} {version} or newer.",
        "i" = "Install it with {.code install.packages(\"{package}\")}."
      ),
      class = "tblsave_error_input",
      call = call
    )
  }
  # A table from an .rds file finds its print and format methods only then.
  loadNamespace(package)
}

# Page settings that the user's session filled in.
.report_session <- function(x) {
  tables <- if (rlang::is_bare_list(x)) x else list(x)
  used <- unique(unlist(lapply(tables, \(t) {
    if (tabular::is_tabular_spec(t)) t@imported$from_session
  })))
  if (length(used) > 0L) {
    cli::cli_inform(
      "From your {.fn set_preset}: {.field {used}}.",
      class = "tblsave_message_session"
    )
  }
}
