# Turn a finished table into a data frame

Get the printed text of a gt, gtsummary, tfrmt, rtables or rlistings
table as a plain data frame, to check it against your data or to use it
in another program. No file is written.

## Usage

``` r
table_to_df(x, ...)
```

## Arguments

- x:

  *The table to turn into a data frame.* `<table>: required`. A table of
  gt, gtsummary, tfrmt, rtables or rlistings, or a list of them.

- ...:

  *The data of a tfrmt.* A tfrmt is only a plan, so give the data it
  formats: `table_to_df(plan, data)`. Not used for other tables.

## Value

*A data frame.* For a list of tables or a gt group, a list with one data
frame for each table.

## Details

**What you get.** One row for each printed row, and one text column for
each printed column, named as in the data. The printed header is the
`"label"` attribute of the column. Four columns come first:

- `.row_type`: `"body"`, `"summary"` or `"grand_summary"`. For rtables
  `"body"`, `"label"` or `"content"`.

- `.group`: the group heading above the row, when a gt table has row
  groups.

- `.parent`: the label of the nearest row above with a smaller indent,
  such as the system organ class of a preferred term.

- `.indent`: the indent level of the row label.

**The rest is in attributes**, each a data frame: `titles`, `columns`
(label, N and spanning headers), `footnotes`, `cells` (each printed cell
with its style), `options` and `source` (the data behind a gt table, not
formatted). `df[rows, ]` drops the attributes, so read them first.

**Without the package.** The function is one file that you can copy:
`usethis::use_standalone("vthanik/tblsave", "table-to-df")`. It needs
only gt and xml2.

## See also

[`read_tables()`](https://vthanik.github.io/tblsave/reference/read_tables.md)
to read the tables of a saved file, and
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md) to
save a table.

## Examples

``` r
# ---- Example 1: Check a gt table against the data ----
#
# The cells are the text that gt prints.
demo <- tabular::cdisc_saf_demo[1:4, c("stat_label", "placebo", "Total")]
tab <- gt::gt(demo, rowname_col = "stat_label") |>
  gt::tab_header("Demographics") |>
  gt::cols_label(placebo = "Placebo")
df <- table_to_df(tab)
all.equal(as.character(df$placebo), demo$placebo)
#> [1] TRUE

# ---- Example 2: Titles and headers ----
#
# What stands around the cells is in the attributes.
attr(df, "titles")
#>    type         text
#> 1 title Demographics
attr(df, "columns")
#>       column   label big_n
#> 1 stat_label            NA
#> 2    placebo Placebo    NA
#> 3      Total   Total    NA
```
