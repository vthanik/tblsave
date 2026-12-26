# Several tables, and changing the page

``` r

library(gt)
library(tblsave)

subjects <- data.frame(
  arm = c("Placebo", "Drug 50", "Drug 100"),
  randomised = c(86, 96, 72),
  completed = c(58, 25, 27)
)
```

## Several tables in one file

Give a list. Each table starts on a new page, and the tables can come
from different packages.

``` r

first <- gt(subjects) |>
  tab_header("Table 1", "Made with gt")
second <- flextable::flextable(subjects) |>
  flextable::set_caption("Table 2: made with flextable") |>
  flextable::autofit()
```

``` r

tblsave(list(first, second), "tables.docx", orientation = "landscape")
```

![Two pages: a gt table and a
flextable](pages_files/figure-html/several-1.png)

![Two pages: a gt table and a
flextable](pages_files/figure-html/several-2.png)

## Page header, footer and paper

[`as_tabular()`](https://vthanik.github.io/tblsave/reference/as_tabular.md)
turns the table into a table of the
[tabular](https://vthanik.github.io/tabular/) package, which writes the
pages. Its `preset()`,
[`paginate()`](https://davidgohel.github.io/flextable/reference/paginate.html)
and [`footnote()`](https://rdrr.io/pkg/kableExtra/man/footnote.html)
then change the page, not the table.

``` r

paged <- as_tabular(first) |>
  tabular::preset(
    orientation = "landscape",
    pagehead = list(
      left = "Protocol: ABC-123",
      right = "Page {page} of {npages}"
    ),
    pagefoot = list(left = "Program: t_ds.R")
  )
```

``` r

tabular::emit(paged, "table-1.rtf")
```

![The page with a header and a
footer](pages_files/figure-html/paged-page-1.png)

## A table that is too wide

`paginate(panels = 2)` puts the columns on two pages and repeats the
first one.

``` r

wide <- as_tabular(gt(subjects, rowname_col = "arm")) |>
  tabular::paginate(panels = 2)
```

![Two pages with the arms and one column of numbers
each](pages_files/figure-html/wide-page-1.png)

![Two pages with the arms and one column of numbers
each](pages_files/figure-html/wide-page-2.png)
