# rtables and rlistings

These packages keep the structure of a table (rows, columns, indents,
page titles and notes) and no fonts or colours.
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
prints them in Arial 9 with bold headers and thin lines.

## rtables

``` r

library(rtables)
library(tblsave)

layout <- basic_table(
  title = "Table 14.1.1",
  subtitles = "Demographics, Safety Population",
  main_footer = "Percentages use the number of subjects in each arm.",
  prov_footer = "Program: t_dm.R",
  show_colcounts = TRUE
) |>
  split_cols_by("ARM") |>
  analyze("AGE", \(x, ...) {
    in_rows(
      "Mean (SD)" = rcell(c(mean(x), sd(x)), format = "xx.x (xx.x)"),
      "Median" = rcell(median(x), format = "xx.x")
    )
  }) |>
  split_rows_by("SEX", split_fun = keep_split_levels(c("F", "M"))) |>
  summarize_row_groups(format = "xx (xx.x%)")

r_table <- build_table(layout, ex_adsl)
r_table
#> Table 14.1.1
#> Demographics, Safety Population
#> 
#> ————————————————————————————————————————————————————
#>             A: Drug X    B: Placebo   C: Combination
#>              (N=134)      (N=134)        (N=132)    
#> ————————————————————————————————————————————————————
#> Mean (SD)   33.8 (6.6)   35.4 (7.9)     35.4 (7.7)  
#> Median         33.0         35.0           35.0     
#> F           79 (59.0%)   77 (57.5%)     66 (50.0%)  
#> M           51 (38.1%)   55 (41.0%)     60 (45.5%)  
#> ————————————————————————————————————————————————————
#> 
#> Percentages use the number of subjects in each arm.
#> 
#> Program: t_dm.R
```

``` r

tblsave(r_table, "t-14-1-1.rtf") # or .docx, .pdf
```

The saved page:

![The rtables table as saved, with titles, column counts and
footers](rtables_files/figure-html/r_table-page-1.png)

Notes set with `fnotes_at_path()`, page titles from `page_by` and
section dividers are kept too.

## tern

tern adds the statistics of clinical tables to rtables. Its tables are
rtables tables, so they are saved in the same way.

``` r

library(tern)

tern_table <- basic_table(
  title = "Table 14.2.1",
  subtitles = "Time to event",
  show_colcounts = TRUE
) |>
  split_cols_by("ARM", ref_group = "A: Drug X") |>
  surv_time("AVAL", is_event = "is_event", var_labels = "Survival (days)") |>
  coxph_pairwise(
    "AVAL",
    is_event = "is_event",
    var_labels = "Compared with A: Drug X"
  ) |>
  build_table(
    ex_adtte |>
      subset(PARAMCD == "OS") |>
      transform(is_event = CNSR == 0)
  )
#> Warning: Non-unique sibling analysis table names. Using Labels instead. Use the table_names argument to analyze to avoid this when analyzing the same variable multiple times.
#>  occured at (row) path: root
tern_table
#> Table 14.2.1
#> Time to event
#> 
#> ————————————————————————————————————————————————————————————————————————————————
#>                              A: Drug X          B: Placebo       C: Combination 
#>                               (N=134)            (N=134)            (N=132)     
#> ————————————————————————————————————————————————————————————————————————————————
#> Survival (days)                                                                 
#>   Median                        96.9               92.3               79.2      
#>     95% CI                 (74.0, 125.3)      (71.2, 102.7)      (55.8, 107.4)  
#>   25% and 75%-ile           37.5, 184.6        32.6, 174.7        26.3, 155.7   
#>   Range                   0.5 to 479.2 {1}   0.4 to 395.9 {1}   1.9 to 326.1 {1}
#> Compared with A: Drug X                                                         
#>   p-value (log-rank)                              0.8512             0.0918     
#>   Hazard Ratio                                     1.03               1.30      
#>   95% CI                                       (0.77, 1.38)       (0.96, 1.75)  
#> ————————————————————————————————————————————————————————————————————————————————
#> 
#> {1} - Censored observation: range minimum
#> ————————————————————————————————————————————————————————————————————————————————
```

The saved page:

![The tern table as
saved](rtables_files/figure-html/tern_table-page-1.png)

## rlistings

``` r

library(rlistings)

listing <- as_listing(
  data.frame(
    subject = c("001-101", "001-101", "001-104", "002-203"),
    term = c("Headache", "Nausea", "Pruritus", "Diarrhoea"),
    severity = c("Mild", "Mild", "Moderate", "Mild")
  ),
  key_cols = "subject",
  main_title = "Listing 16.2.7: Adverse Events",
  main_footer = "Sorted by subject."
)
listing
#> Listing 16.2.7: Adverse Events
#> 
#> ——————————————————————————————
#> subject     term      severity
#> ——————————————————————————————
#> 001-101   Headache      Mild  
#>            Nausea       Mild  
#> 001-104   Pruritus    Moderate
#> 002-203   Diarrhoea     Mild  
#> ——————————————————————————————
#> 
#> Sorted by subject.
```

The saved page:

![The listing as saved, with each subject printed
once](rtables_files/figure-html/listing-page-1.png)
