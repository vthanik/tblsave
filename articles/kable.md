# kable, tinytable and others

Packages that make HTML tables are read from their HTML, with the styles
that come with it.

## kable and kableExtra

``` r

library(tblsave)
library(kableExtra)

sites <- data.frame(
  Site = c("701", "710", "704"),
  Placebo = c("14 (16.3)", "11 (12.8)", "9 (10.5)"),
  Active = c("12 (16.7)", "10 (13.9)", "8 (11.1)")
)

kable_table <- kbl(
  sites,
  format = "html",
  caption = "Enrolment by site",
  align = "lcc"
) |>
  kable_classic(full_width = FALSE) |>
  add_header_above(c(" " = 1, "Treatment" = 2)) |>
  row_spec(1, bold = TRUE, background = "#eef3f8") |>
  footnote(general = "Subjects and percentages.")
kable_table
```

[TABLE]

Enrolment by site {.table .lightable-classic .caption-top
style="font-family: \"Arial Narrow\", \"Source Sans Pro\", sans-serif; width: auto !important; margin-left: auto; margin-right: auto;border-bottom: 0;"}

``` r

tblsave(kable_table, "sites.docx") # or .rtf, .pdf
```

The saved page:

![The kableExtra table as
saved](kable_files/figure-html/kable_table-page-1.png)

Ask for `format = "html"` or Markdown. A kable made for LaTeX is LaTeX
code, and
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
stops with a message that says so.

## tinytable

``` r

library(tinytable)

tiny_table <- tt(
  sites,
  caption = "Enrolment by site",
  notes = "Safety population."
) |>
  group_tt(j = list("Treatment" = 2:3)) |>
  style_tt(i = 1, background = "#fff3cd", bold = TRUE) |>
  style_tt(j = 2:3, align = "c")
tiny_table
```

|                    | Treatment |           |
|--------------------|-----------|-----------|
| Site               | Placebo   | Active    |
| 701                | 14 (16.3) | 12 (16.7) |
| 710                | 11 (12.8) | 10 (13.9) |
| 704                | 9 (10.5)  | 8 (11.1)  |
| Safety population. |           |           |

Enrolment by site {#tinytable_gzegvv0wlr5e49bg3szd .table .tinytable
style="width: auto; margin-left: auto; margin-right: auto;"
quarto-disable-processing="true"}

The saved page:

![The tinytable as saved](kable_files/figure-html/tiny_table-page-1.png)

modelsummary makes tinytables, so its tables are saved in the same way.

## table1

``` r

library(table1)

subjects <- data.frame(
  arm = rep(c("Placebo", "Drug 100"), each = 6),
  age = c(74, 81, 69, 77, 80, 72, 70, 75, 79, 68, 73, 76),
  sex = rep(c("F", "M", "F"), 4)
)
label(subjects$age) <- "Age (years)"
label(subjects$sex) <- "Sex"

table1_table <- table1(~ age + sex | arm, data = subjects)
table1_table
```

[TABLE]

The saved page:

![The table1 table as
saved](kable_files/figure-html/table1_table-page-1.png)

## Other packages

`htmlTable`, `tables`, `formattable`, `xtable` and `tableone` tables are
saved in the same way. A table that you have as HTML text works too:

``` r

web_table <- htmltools::HTML(
  "<table>
     <tr><th>Arm</th><th style='color: #b02a37'>Deaths</th></tr>
     <tr><td>Placebo</td><td>2</td></tr>
     <tr><td>Drug 50</td><td>1</td></tr>
   </table>"
)
```

The saved page:

![The HTML table as saved, with a red
heading](kable_files/figure-html/web_table-page-1.png)

Interactive tables, such as those of reactable and DT, cannot be saved.
Make a gt or kable table from the same data.
