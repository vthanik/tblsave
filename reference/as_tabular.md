# Turn a finished table into a tabular table

Read a table made with another package, with its text, colours, borders,
fonts, merged cells and notes.
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
does this for you; call `as_tabular()` when you want to change the pages
before you save.

## Usage

``` r
as_tabular(x)
```

## Arguments

- x:

  *The table.* `<table>: required`. A table made with gt, gtsummary,
  tfrmt, rtables, rlistings, flextable, huxtable, kable, kableExtra,
  tinytable, modelsummary, table1, formattable, xtable, htmlTable,
  tables or tableone. A gt group, or an rtables table with `page_by`
  splits, gives a list of tables. A data frame is passed to
  [`tabular::tabular()`](https://vthanik.github.io/tabular/reference/tabular.html).

## Value

*A `tabular_spec`, or a list of them.* Pass it to
[`tabular::emit()`](https://vthanik.github.io/tabular/reference/emit.html).

## Details

**What you can add.**
[`tabular::paginate()`](https://vthanik.github.io/tabular/reference/paginate.html),
[`tabular::preset()`](https://vthanik.github.io/tabular/reference/preset.html)
and
[`tabular::footnote()`](https://vthanik.github.io/tabular/reference/footnote.html)
work on the result. Then save it with
[`tabular::emit()`](https://vthanik.github.io/tabular/reference/emit.html).
The table's own look is kept: styles from
[`tabular::set_preset()`](https://vthanik.github.io/tabular/reference/set_preset.html)
are not used.

**Page settings.** Paper, orientation, margins and page bands come from
the table where it sets them, then from
[`tabular::set_preset()`](https://vthanik.github.io/tabular/reference/set_preset.html),
then from the defaults of tabular. A message names what came from your
session.

**Fonts.** A table that asks for "the system's own font", as gt does by
default, is saved in Arial, because a file has no system font.

**Default looks.** rtables and rlistings objects hold no fonts or
colours. They are saved in Arial 9 with bold headers and thin lines. A
huxtable without a font is saved in Arial too.

**kable.** A table made with `format = "html"` or as Markdown is read. A
plain kable gets thin grey lines, and one with kableExtra themes gets
the colours and lines of kableExtra's own style sheets.

**xtable.** The lines are those of its LaTeX tables: above and below the
heading, and below the last row. `options(xtable.hline.after = )` and
bars in `align` are followed.

**HTML.** Tables of tinytable, modelsummary, table1, htmlTable,
formattable and tables are read from the HTML they write, and so is a
table in
[`htmltools::HTML()`](https://rstudio.github.io/htmltools/reference/HTML.html).
Nothing is downloaded, so a style sheet or picture on the internet has
no effect.

**Column widths.** A set width grows when a word does not fit in it.

**Spanning headers.** The lines under two neighbours touch. gt leaves a
small gap between them.

## See also

[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md) to
read and save in one step.

## Examples

``` r
# ---- Example 1: Split a wide gt table over two sets of columns ----
#
# The first column repeats on both pages, and the fill of the title row is
# kept.
demo <- tabular::cdisc_saf_demo[1:4, ]
demo |>
  gt::gt(rowname_col = "stat_label", groupname_col = "variable") |>
  gt::tab_header("Table 14.1.1 Demographics") |>
  gt::tab_style(gt::cell_fill("#EEF3F8"), gt::cells_title()) |>
  as_tabular() |>
  tabular::paginate(panels = 2)

#tabular-eabadf4f2e { font-family: Arial, Helvetica, "Nimbus Sans", "Liberation Sans", sans-serif; color: #212529; margin: 1.5rem; font-size: 12pt; line-height: 1.3; }
#tabular-eabadf4f2e .tabular-content { width: fit-content; max-width: 100%; margin: 0 auto; }
#tabular-eabadf4f2e p { line-height: inherit; }
#tabular-eabadf4f2e .tabular-title { font-size: 12pt; font-weight: 600; text-align: center; margin: 0; }
#tabular-eabadf4f2e .tabular-caption { margin: 0; padding: 0; color: inherit; }
#tabular-eabadf4f2e .tabular-pad { margin: 0; line-height: 1; }
#tabular-eabadf4f2e .tabular-table-wrap { overflow-x: auto; margin: .2rem 0; }
#tabular-eabadf4f2e .tabular-table { border-collapse: collapse; font-size: 12pt; margin: 0 auto; }
#tabular-eabadf4f2e .tabular-table { --bs-table-bg: transparent; --bs-table-accent-bg: transparent; --bs-table-border-color: transparent; width: auto; }
#tabular-eabadf4f2e .tabular-table > :not(caption) > * > * { border-bottom-width: 0; box-shadow: none; }
#tabular-eabadf4f2e .tabular-table th, #tabular-eabadf4f2e .tabular-table td { padding: 0 .6rem; }
#tabular-eabadf4f2e .tabular-table td { text-align: left; vertical-align: top; }
#tabular-eabadf4f2e .tabular-table thead th { font-weight: 600; text-align: left; vertical-align: bottom; }
#tabular-eabadf4f2e .tabular-table thead tr.tabular-panel-row th { border-top: none; padding: 0 0 .3rem; }
#tabular-eabadf4f2e .tabular-table tbody tr td { border-top: none; }
#tabular-eabadf4f2e .tabular-table thead th.tabular-band { text-align: center; }
#tabular-eabadf4f2e .tabular-panel-note span { display: block; margin: 0 .3rem; border-radius: 3px; background: #eceff1; color: #495057; font: 400 .8em/1.6 system-ui, sans-serif; text-align: center; }
#tabular-eabadf4f2e .tabular-subgroup td { text-align: center; vertical-align: middle; padding: .15rem .6rem; }
#tabular-eabadf4f2e .tabular-subgroup-label { font-weight: 600; }
#tabular-eabadf4f2e .tabular-subgroup-bign td { text-align: center; border-bottom: 1px solid #adb5bd; }
#tabular-eabadf4f2e .tabular-subgroup-closed td { border-bottom: 1px solid #adb5bd; }
#tabular-eabadf4f2e .tabular-group-header td { font-weight: 600; text-align: left; }
#tabular-eabadf4f2e .tabular-blank-row td { padding: 0; border: none; }
#tabular-eabadf4f2e .tabular-value { white-space: nowrap; }
#tabular-eabadf4f2e .text-left { text-align: left; }
#tabular-eabadf4f2e .text-center { text-align: center; }
#tabular-eabadf4f2e .text-right { text-align: right; }
#tabular-eabadf4f2e .tabular-table thead th.text-left { text-align: left; }
#tabular-eabadf4f2e .tabular-table thead th.text-center { text-align: center; }
#tabular-eabadf4f2e .tabular-table thead th.text-right { text-align: right; }
#tabular-eabadf4f2e .tabular-table td.text-left { text-align: left; }
#tabular-eabadf4f2e .tabular-table td.text-center { text-align: center; }
#tabular-eabadf4f2e .tabular-table td.text-right { text-align: right; }
#tabular-eabadf4f2e .valign-top, #tabular-eabadf4f2e .tabular-table td.valign-top, #tabular-eabadf4f2e .tabular-table thead th.valign-top { vertical-align: top; }
#tabular-eabadf4f2e .valign-middle, #tabular-eabadf4f2e .tabular-table td.valign-middle, #tabular-eabadf4f2e .tabular-table thead th.valign-middle { vertical-align: middle; }
#tabular-eabadf4f2e .valign-bottom, #tabular-eabadf4f2e .tabular-table td.valign-bottom, #tabular-eabadf4f2e .tabular-table thead th.valign-bottom { vertical-align: bottom; }
#tabular-eabadf4f2e .tabular-footnote { font-size: 12pt; color: #495057; margin: 0; }
#tabular-eabadf4f2e .tabular-empty { font-style: italic; color: #6c757d; }
#tabular-eabadf4f2e .tabular-page-break-row { display: none; }
#tabular-eabadf4f2e { --tabular-border-color: #212529; --tabular-border-color-muted: #adb5bd; --tabular-chrome-color: #495057; }
#tabular-eabadf4f2e .tabular-chrome-wrap { width: fit-content; max-width: 100%; margin: 0 auto; }
#tabular-eabadf4f2e .tabular-page-header, #tabular-eabadf4f2e .tabular-page-footer { display: flex; justify-content: space-between; align-items: center; width: 100%; padding: .5rem 0; font-size: 11pt; color: var(--tabular-chrome-color); }
#tabular-eabadf4f2e .tabular-page-header { margin-bottom: 1rem; }
#tabular-eabadf4f2e .tabular-page-footer { margin-top: 1rem; }
#tabular-eabadf4f2e .tabular-page-header-left, #tabular-eabadf4f2e .tabular-page-footer-left { flex: 1; text-align: left; }
#tabular-eabadf4f2e .tabular-page-header-center, #tabular-eabadf4f2e .tabular-page-footer-center { flex: 1; text-align: center; }
#tabular-eabadf4f2e .tabular-page-header-right, #tabular-eabadf4f2e .tabular-page-footer-right { flex: 1; text-align: right; }
@media print { #tabular-eabadf4f2e .tabular-table-wrap { overflow-x: visible; margin: 0; } #tabular-eabadf4f2e .tabular-table tr { page-break-inside: avoid; } #tabular-eabadf4f2e .tabular-page-header, #tabular-eabadf4f2e .tabular-page-footer { display: none; } #tabular-eabadf4f2e .tabular-page-break-row { display: table-row; page-break-before: always; break-before: page; } #tabular-eabadf4f2e .tabular-page-break-row td { border: none; padding: 0; height: 0; line-height: 0; font-size: 0; } #tabular-eabadf4f2e .tabular-table + .tabular-table { page-break-before: always; break-before: page; } }

Table 14.1.1 Demographics



```
