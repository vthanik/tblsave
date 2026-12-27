# Save a table as RTF, DOCX or PDF, with its look kept

Give it a file name and the table you made with gt, gtsummary, tfrmt,
rtables, rlistings, flextable, huxtable, kable, kableExtra, tinytable
and others;
[`as_tabular()`](https://vthanik.github.io/tblsave/reference/as_tabular.md)
has the full list. Colours, borders, fonts, merged cells, alignment,
spanning headers and notes are saved as they are. Each package's own
colours reach the page.

## Usage

``` r
tblsave(x, file, orientation = NULL, strict = FALSE)
```

## Arguments

- x:

  *What to save.* `<table | list>: required`. One table, or a list that
  may mix tables of different packages with
  [`tabular::tabular()`](https://vthanik.github.io/tabular/reference/tabular.html)
  tables and
  [`tabular::figure()`](https://vthanik.github.io/tabular/reference/figure.html)
  pages. A list becomes one file.

- file:

  *Where to save it.* `<character(1)>: required`. The ending decides the
  format: `.rtf`, `.docx` or `.pdf`.

- orientation:

  *Turn the page.* `<character(1)> | NULL`. `"portrait"` or
  `"landscape"`, for every table in `x`. `NULL` keeps what the table
  asks for.

- strict:

  *Refuse to save a table that would lose something.*
  `<logical(1)>: default FALSE`. `TRUE` turns the warning into an error
  and writes no file.

## Value

*The path of the file, invisibly.*

## Details

**Nothing is lost in silence.** A warning names everything that paper
cannot show, such as an interactive table, and everything that is close
but not the same.

**A wide table is made to fit.** Paper does not scroll, so a table wider
than the page is made smaller. If its text would fall below 8 points,
the columns are split over pages instead, with the first column on each.
The warning says which. `orientation = "landscape"` gives more room, and
[`as_tabular()`](https://vthanik.github.io/tblsave/reference/as_tabular.md)
keeps the full size, for you to split with
[`tabular::paginate()`](https://vthanik.github.io/tabular/reference/paginate.html).

**PDF files** are made by Typst, or by LaTeX when Typst is not
installed. See
[`tabular::check_setup()`](https://vthanik.github.io/tabular/reference/check_setup.html).

## See also

[`as_tabular()`](https://vthanik.github.io/tblsave/reference/as_tabular.md)
to change the pages before you save.

## Examples

``` r
# ---- Example 1: A gt table with a red cell, saved for Word ----
#
# gt's own RTF writer drops the colour and the underline; here both stay.
demo <- tabular::cdisc_saf_demo[1:4, ]
demography <- demo |>
  gt::gt(rowname_col = "stat_label", groupname_col = "variable") |>
  gt::tab_header("Table 14.1.1", "Demographics, Safety Population") |>
  gt::tab_spanner("Active", c("drug_50", "drug_100")) |>
  gt::tab_style(
    gt::cell_text(color = "red", decorate = "underline"),
    gt::cells_body("drug_100", rows = 2)
  )
file <- tempfile(fileext = ".rtf")
tblsave(demography, file)

# ---- Example 2: Two tables in one landscape file ----
#
# Each table starts on a new page, and page numbers run through the file.
counts <- gt::gt(tabular::cdisc_saf_n)
file <- tempfile(fileext = ".docx")
tblsave(list(demography, counts), file, orientation = "landscape")
```
