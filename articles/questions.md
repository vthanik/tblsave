# Questions people ask

These questions come from Stack Overflow and from the issue lists of the
table packages. Each answer has code to copy. Change the table and the
file name.

``` r

library(gt)
library(tblsave)
```

## How do I put a gt table with small plots into Word?

Save it as a `.docx` file. The table stays a real Word table, with text
you can edit. Only the small plots become pictures.

``` r

library(gtExtras)

visits <- tibble::tibble(
  Subject = c("Jim", "Tim", "Tom"),
  Min = c(49, 37, 1),
  Max = c(75, 60, 86),
  Trend = list(
    c(60, 49, 55, 75, 70, 62),
    c(37, 58, 40, 60, 44, 51),
    c(30, 1, 45, 40, 86, 80)
  )
)

spark_table <- gt(visits) |>
  tab_spanner("Values", c(Min, Max)) |>
  gt_plt_sparkline(Trend, same_limit = TRUE)
```

``` r

tblsave(spark_table, "table.docx")
```

![A table with a small line plot in each
row](questions_files/figure-html/spark_table-page-1.png)

To add the saved table to a report you already have, use the officer
package:

``` r

library(officer)

read_docx("report.docx") |>
  body_add_docx("table.docx") |>
  print(target = "report-with-table.docx")
```

Word puts the table into the report when you open the new file.

## My table is cut off at the edge of the page

[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
measures the table. If it is too wide, the text gets smaller. If that is
not enough, the columns go over several pages, with the first column on
each page. A warning tells you which of the two happened.

For more room, turn the page:

``` r

tblsave(wide_table, "table.pdf", orientation = "landscape")
```

## My table is longer than one page

You do not need an option. The title and the column labels print again
on every page.

## How do I save many tables in one file?

Put them in a list. Each table starts on a new page. A plot can be in
the list too, inside
[`tabular::figure()`](https://vthanik.github.io/tabular/reference/figure.html).

``` r

tables <- lapply(split(iris, iris$Species), \(d) gt(head(d)))
tblsave(tables, "tables.docx")
```

## Saving a PDF fails with a Chrome error

[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
does not use Chrome. It makes the PDF with Typst, which comes with
Quarto. If Typst is missing, it uses LaTeX. To see what your computer
has, type:

``` r

tabular::check_setup()
```

## kableExtra colours and header groups are lost in Word

Make the table with `format = "html"`, then save it:

``` r

library(kableExtra)

cars_table <- kbl(head(mtcars[1:6], 4), format = "html") |>
  kable_classic(full_width = FALSE) |>
  add_header_above(c(" " = 1, "Engine" = 3, "Other" = 3)) |>
  row_spec(3, bold = TRUE, color = "white", background = "#D7261E")
```

``` r

tblsave(cars_table, "cars.docx")
```

![The kableExtra table with two header groups and one red
row](questions_files/figure-html/cars_table-page-1.png)

## Line breaks, raised numbers and symbols come out wrong

Write them the way the table package asks for.
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
keeps them.

``` r

units_table <- data.frame(
  test = c("Leukocytes", "Glucose"),
  value = c("5.1", "<0.01")
) |>
  gt() |>
  cols_label(
    test = md("Lab test<br>*unit*"),
    value = html("Mean<br>(10<sup>9</sup>/L)")
  ) |>
  tab_footnote("Below the limit \u2264 0.01.", cells_body(value, 2))
```

![Column labels on two lines with a raised 9, and a
footnote](questions_files/figure-html/units_table-page-1.png)

## What about formulas?

A formula of a gt table prints on one line, such as *s*² = (*a* +
*b*)/2. A warning tells you so. For a drawn formula, save a picture of
it and show that with
[`gt::fmt_image()`](https://gt.rstudio.com/reference/fmt_image.html).

## How do I know that nothing was lost?

[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
names in a warning what it had to change or leave out. To stop instead
of saving such a file, add `strict = TRUE`:

``` r

tblsave(spark_table, tempfile(fileext = ".docx"), strict = TRUE)
#> Error in `tblsave()`:
#> ! 1 thing in the table cannot be saved as it is.
#> ! approximated: an SVG image, saved as a 300 dpi picture
#> ℹ Use `strict = FALSE` to save anyway.
```

## What `tblsave()` cannot do

- It does not write Excel, PowerPoint or picture files.
- It does not put two tables side by side on a page.
- It does not keep what only works in a browser, such as sorting by a
  click.
