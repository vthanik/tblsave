# gt, gtsummary and tfrmt

Build the table as you always do, then give it to
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md).
Each example shows the table in the browser first and the saved page
below it.

## gt

``` r

library(gt)
library(tblsave)

events <- data.frame(
  term = c("Any event", "Pruritus", "Erythema", "Rash"),
  placebo = c("65 (75.6)", "8 (9.3)", "8 (9.3)", "5 (5.8)"),
  active = c("68 (94.4)", "25 (34.7)", "14 (19.4)", "8 (11.1)")
)

gt_table <- gt(events, rowname_col = "term") |>
  tab_header("Table 14.3.1", "Adverse Events, Safety Population") |>
  tab_spanner("Treatment", c(placebo, active)) |>
  cols_label(placebo = "Placebo", active = "Drug 100") |>
  cols_align("center", c(placebo, active)) |>
  tab_style(
    list(
      cell_fill("#fff3cd"),
      cell_text(color = "#b02a37", weight = "bold", decorate = "underline"),
      cell_borders(color = "#0d6efd", weight = px(2))
    ),
    cells_body(active, term == "Pruritus")
  ) |>
  tab_footnote("Most frequent term.", cells_stub("Pruritus"))
gt_table
```

[TABLE]

``` r

tblsave(gt_table, "t-14-3-1.rtf") # or .docx, .pdf
```

The saved page:

![The gt table as saved, with the same fill, red text and blue
border](gt_files/figure-html/gt_table-page-1.png)

A [`gt_group()`](https://gt.rstudio.com/reference/gt_group.html) gives
one file with each table on its own page.

## gtsummary

``` r

library(gtsummary)

summary_table <- trial |>
  tbl_summary(by = trt, include = c(age, grade, response), missing = "no") |>
  add_p() |>
  bold_labels()
summary_table
```

[TABLE]

The saved page:

![The gtsummary table as
saved](gt_files/figure-html/summary_table-page-1.png)

## gtExtras

Bars, dots and small plots are drawn as pictures.

``` r

library(gtExtras)

response <- data.frame(
  Arm = c("Placebo", "Low dose", "High dose"),
  Subjects = c(86, 84, 84),
  Response = c(21, 48, 63)
)
extras_table <- gt(response) |>
  gt_theme_guardian() |>
  gt_plt_bar_pct(Response, scaled = TRUE, fill = "steelblue", labels = TRUE)
extras_table
```

[TABLE]

The saved page:

![The gtExtras table as
saved](gt_files/figure-html/extras_table-page-1.png)

Pictures from the web are left out, because
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
downloads nothing. Text that shows only under the mouse cannot be
printed. A warning names both.

## tfrmt

``` r

library(tfrmt)

results <- data.frame(
  group = "Age (years)",
  label = rep(c("Mean", "SD"), 2),
  column = rep(c("Placebo", "Drug 100"), each = 2),
  param = rep(c("mean", "sd"), 2),
  value = c(75.21, 8.59, 73.78, 7.94)
)

plan <- tfrmt(
  group = group,
  label = label,
  column = column,
  param = param,
  value = value,
  title = "Table 14.1.1",
  body_plan = body_plan(
    frmt_structure(group_val = ".default", label_val = "Mean", frmt("xx.x")),
    frmt_structure(group_val = ".default", label_val = "SD", frmt("xx.xx"))
  )
)
tfrmt_table <- print_to_gt(plan, results)
tfrmt_table
```

[TABLE]

The saved page:

![The tfrmt table as saved](gt_files/figure-html/tfrmt_table-page-1.png)

Save the result of
[`print_to_gt()`](https://gsk-biostatistics.github.io/tfrmt/reference/print_to_gt.html),
not the plan: the plan holds no numbers.
