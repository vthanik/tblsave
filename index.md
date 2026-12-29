# tblsave

`tblsave` saves a table you made with another R package as a Word
(`.docx`), RTF or PDF file, and the file looks like the table you made.
Colours, borders, fonts, merged cells, alignment, spanning headers and
notes are kept.

## Why

On gt 1.4.0 we made one cell red, bold and underlined, with a yellow
fill and a blue border, and saved it with gt’s own
[`gtsave()`](https://gt.rstudio.com/reference/gtsave.html). The RTF file
had none of the five. The Word file kept the red, the bold and the
yellow, lost the underline, and drew the border in grey.
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
keeps all five in all three formats.

## Installation

`tblsave` is not on CRAN yet. Install the development version from
GitHub:

``` r

# install.packages("pak")
pak::pak("vthanik/tblsave")
# or
remotes::install_github("vthanik/tblsave")
```

Both also install the development version of
[tabular](https://github.com/vthanik/tabular), which writes the pages.

## Which tables

| Made with | Note |
|----|----|
| gt, gtsummary, tfrmt |  |
| gtExtras | Its bars and dots are saved as pictures. Pictures from the web are left out, with a warning |
| rtables, rlistings, tern | They hold no fonts or colours; you get Arial 9 and thin lines |
| flextable, huxtable |  |
| kable, kableExtra | Use `format = "html"` or Markdown, not LaTeX |
| tinytable, modelsummary |  |
| table1, tables, htmlTable |  |
| formattable | A bar behind a number becomes a colour behind its text |
| xtable | With the lines of its LaTeX tables |
| tableone | As [`print()`](https://rdrr.io/r/base/print.html) shows it |
| [`htmltools::HTML()`](https://rstudio.github.io/htmltools/reference/HTML.html) | Any table written as HTML |

Interactive tables (reactable, DT) cannot be saved. r2rtf tables are
saved without their look, with a warning, because r2rtf writes its own
RTF.

## Requirements

You need R 4.3 or newer. gt 1.4.0 is installed with `tblsave`. If
another package makes your tables, you need its current release:
gtsummary 2.7.0, tfrmt 0.4.0, rtables 0.6.17, rlistings 0.2.13,
flextable 0.10.5, huxtable 6.0.2 or tinytable 0.20.0. Older releases are
not supported, so a site with a frozen R library has to update first.

RTF and DOCX need nothing else. PDF needs Typst, which comes with
[Quarto](https://quarto.org), or LaTeX. Run
[`tabular::check_setup()`](https://vthanik.github.io/tabular/reference/check_setup.html)
to see what your computer has.

## Save a table

``` r

library(gt)
library(tblsave)

demography <- head(exibble, 4) |>
  gt(rowname_col = "char") |>
  tab_header("Table 1", "A small example") |>
  tab_style(
    cell_text(color = "red", decorate = "underline"),
    cells_body(num, rows = 2)
  )

tblsave(demography, "table-1.rtf")
```

The end of the file name picks the format. Change `.rtf` to `.docx` or
`.pdf` for the other two.

To put several tables in one file, give a list. Each table starts on a
new page:

``` r

tblsave(list(demography, gt(head(mtcars))), "tables.docx", orientation = "landscape")
```

To change the pages first, turn the table into a `tabular` table. This
one splits a wide table over two sets of columns:

``` r

as_tabular(demography) |>
  tabular::paginate(panels = 2) |>
  tabular::emit("table-1.pdf")
```

## Read a file back

[`read_tables()`](https://vthanik.github.io/tblsave/reference/read_tables.md)
gives you the tables of a finished RTF, DOCX or PDF file as data frames,
so that a program can compare what was printed with your data:

``` r

tables <- read_tables("table-1.rtf")
tables[[1]]
```

You always get a list, even for one table. All columns are text, exactly
as printed. A table that runs over several pages comes back as one, and
figures are skipped with a message.

RTF and DOCX files hold real cells, so they can be trusted. PDF files do
not: the columns are worked out from the gaps between the words, and
that sometimes fails. We made 618 PDFs from our own test tables and
compared them with the RTF of the same tables. 579 came back right, word
for word, and the other 39 did not. Most of those have text that runs
off the page or cells that wrap in unusual ways. Look at what you get
from a PDF before you use it. You also need the pdftools package.

## Get a data frame from a finished table

You have a gt, gtsummary, tfrmt, rtables or rlistings table and want its
contents as a plain data frame.
[`table_to_df()`](https://vthanik.github.io/tblsave/reference/table_to_df.md)
does that:

``` r

df <- tblsave::table_to_df(my_table)
attr(df, "columns")    # header labels, N and spanners
attr(df, "titles")     # titles and subtitles
attr(df, "footnotes")  # notes, and the cells that carry their marks
attr(df, "cells")      # every printed cell with its colours, font and borders
```

Each printed row is one row of `df`, with the group and the parent label
beside it. A list or a `gt_group` gives a list of data frames. rtables
objects hold no colours, so for those you get the alignment and the
indent only.

The function also works without tblsave, as one file that you copy into
your project:

``` r

usethis::use_standalone("vthanik/tblsave", "table-to-df")
```

Or download
[`standalone-table-to-df.R`](https://github.com/vthanik/tblsave/blob/main/R/standalone-table-to-df.R)
and run [`source()`](https://rdrr.io/r/base/source.html) on it.

## What you are told

Some things have no place on paper, such as a table with a search box.
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
still saves the file and names each of them in a warning. If a file with
something missing is no use to you, ask for an error instead:

``` r

tblsave(demography, "table-1.rtf", strict = TRUE)
```

## How it compares

We made one small table for each feature (bold, a cell colour, a border,
a merged cell, a note and so on), 21 in all, and saved it twice: with
the package’s own function (“own” in the tables below) and with
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md). A
script then looked for the feature inside the file. Features that a
package does not have are left out, which is why the totals differ.

| Table from       | Word, own | Word, tblsave | RTF, own | RTF, tblsave |
|------------------|-----------|---------------|----------|--------------|
| gt 1.4.0         | 11 of 18  | 18 of 18      | 5 of 18  | 18 of 18     |
| flextable 0.10.5 | 21 of 21  | 21 of 21      | 20 of 21 | 21 of 21     |
| huxtable 6.0.2   | 15 of 17  | 17 of 17      | 16 of 17 | 17 of 17     |

So the gain is large for gt and small for the other two. If you use
flextable and only need Word files, its own `save_as_docx()` already
does the job. officer has no row here because its `body_add_table()`
cannot style a single cell; flextable is the package that adds this to
officer.

Time to save 1,000 rows and 6 columns on a Mac mini M4:

| Table from | Word, own | Word, tblsave | RTF, own    | RTF, tblsave |
|------------|-----------|---------------|-------------|--------------|
| gt         | 18.4 s    | 2.0 s         | 2.3 s       | 1.8 s        |
| flextable  | 5.9 s     | 9.5 s         | 0.8 s       | 9.5 s        |
| huxtable   | 10.5 s    | 1.6 s         | under 0.1 s | 1.5 s        |

The others also do things that `tblsave` does not. flextable and
huxtable write PowerPoint files, huxtable writes Excel files, and
flextable can number its captions with a Word field. The RTF files of
`tblsave` are 1.4 to 2.2 times as large. We did not score PDF files or
decimal alignment. To run the comparison yourself, use
`tools/scorecard.R` in the source.

## Limits

- Every table is printed in the middle of the page. A gt table with
  `table.align` or a side margin is moved there, with a warning.
- rtables and rlistings tables hold no fonts or colours. They are saved
  in Arial 9 with bold headers and thin lines.
- A listing prints a repeated key once, not again at the top of the next
  page.
- Lines under two neighbouring spanning headers touch. gt leaves a small
  gap between them.
- A table that asks for “the system’s own font”, as gt does by default,
  is saved in Arial.
- [`read_tables()`](https://vthanik.github.io/tblsave/reference/read_tables.md)
  cannot read scanned pages or old `.doc` files, and says so.
- Pictures from the internet are not downloaded. Use a picture file on
  your computer.
- The result was compared by a program with the HTML that gt, flextable
  and huxtable write, and by eye in PDF. It has not been checked in
  Microsoft Word yet, so please open an issue if Word shows something
  else.
