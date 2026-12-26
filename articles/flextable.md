# flextable and huxtable

## flextable

``` r

library(flextable)
library(tblsave)

visits <- data.frame(
  visit = c("Baseline", "Week 8", "Week 16"),
  placebo = c(17.6, 16.7, 17.1),
  active = c(19.2, 22.8, 19.6)
)

flex_table <- flextable(visits) |>
  set_header_labels(
    visit = "Visit",
    placebo = "Placebo",
    active = "Drug 100"
  ) |>
  add_header_row(values = c("", "Mean ALT (U/L)"), colwidths = c(1, 2)) |>
  theme_vanilla() |>
  align(j = 2:3, align = "center", part = "all") |>
  bg(i = ~ active > 20, j = "active", bg = "#f8d7da") |>
  color(i = ~ active > 20, j = "active", color = "#b02a37") |>
  add_footer_lines("ALT = alanine aminotransferase.") |>
  autofit()
flex_table
```

|                                 | Mean ALT (U/L) |          |
|---------------------------------|----------------|----------|
| Visit                           | Placebo        | Drug 100 |
| Baseline                        | 17.6           | 19.2     |
| Week 8                          | 16.7           | 22.8     |
| Week 16                         | 17.1           | 19.6     |
| ALT = alanine aminotransferase. |                |          |

``` r

tblsave(flex_table, "t-14-3-10.pdf") # or .docx, .rtf
```

The saved page:

![The flextable as saved, with the high value in
red](flextable_files/figure-html/flex_table-page-1.png)

flextable writes good Word and RTF files itself.
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
adds PDF without Word, and puts flextables in one file with tables from
other packages.

## huxtable

``` r

library(huxtable)

hux_table <- hux(
  Site = c("701", "710", "704"),
  Enrolled = c(41, 31, 25),
  Completed = c(28, 19, 20)
) |>
  set_bold(1, everywhere) |>
  set_background_color(1, everywhere, "#1f3a5f") |>
  set_text_color(1, everywhere, "white") |>
  set_background_color(evens, everywhere, "#eef3f8") |>
  set_bottom_border(final(1), everywhere) |>
  set_align(everywhere, 2:3, "center") |>
  set_width(0.5)
hux_table
```

| Site | Enrolled | Completed |
|------|:--------:|:---------:|
| 701  |    41    |    28     |
| 710  |    31    |    19     |
| 704  |    25    |    20     |

The saved page:

![The huxtable as saved, with its dark header and striped
rows](flextable_files/figure-html/hux_table-page-1.png)
