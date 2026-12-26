# Reading a file back

[`read_tables()`](https://vthanik.github.io/tblsave/reference/read_tables.md)
returns the tables of a finished file as data frames, so a program can
compare what was printed with the data.

``` r

library(gt)
library(tblsave)

events <- data.frame(
  term = c("Any event", "Pruritus", "Rash"),
  placebo = c("65 (75.6)", "8 (9.3)", "5 (5.8)"),
  active = c("68 (94.4)", "25 (34.7)", "8 (11.1)")
)
file <- tempfile(fileext = ".rtf")
gt(events) |>
  tab_header("Table 14.3.1") |>
  tblsave(file)

printed <- read_tables(file)
printed
#> 1 table
#> [[1]] Table 14.3.1: 3 x 3, confidence high
```

You always get a list, also for one table. Every column is text, exactly
as printed:

``` r

printed[[1]]
#>        term   placebo    active
#> 1 Any event 65 (75.6) 68 (94.4)
#> 2  Pruritus   8 (9.3) 25 (34.7)
#> 3      Rash   5 (5.8)  8 (11.1)
```

## Compare with the data

``` r

all.equal(
  unname(as.matrix(printed[[1]])),
  unname(as.matrix(events))
)
#> [1] TRUE
```

## What to expect

| File | Result |
|----|----|
| RTF, DOCX | Real cells, so the values can be trusted |
| PDF | Columns are worked out from the gaps between words. 579 of our 618 test files came back right |
| Scanned page, old `.doc` | An error that says why |

A table over several pages comes back as one, without the repeated
headers. Figures are skipped with a message.
