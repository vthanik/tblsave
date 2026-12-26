# Read the tables of an RTF, DOCX or PDF file into data frames

Get the printed text of each table back, one data frame for each table,
to compare a finished file with your data. It reads files made by
[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md)
and by other programs.

## Usage

``` r
read_tables(file)
```

## Arguments

- file:

  *The file to read.* `<character(1)>: required`. An RTF, DOCX or PDF
  file. The content decides how it is read, not the file name.

## Value

*A list of data frames, even for one table.* Use
`read_tables(file)[[1]]` for the first. `attr(x, "details")` holds one
row for each table with its titles, header, notes, and a `confidence`:
`"high"` when the file marks its header rows, `"medium"` when they were
guessed, `"low"` for a PDF.

## Details

**What you get.** The text as printed: `"53 (61.6)"` stays one text, and
every column is a character column. Spaces that only line up numbers are
removed, and so are blank rows. A merged cell gives its text once, in
its first row and column.

**Column names** are the lowest header text above each column. When two
columns have the same text, the spanning header goes in front of it, as
in `"Active: n"`.

**Footnote marks.** A raised mark is removed from a cell when a note
starts with the same mark. Other raised text, such as the 2 of a square
metre, stays.

**Tables over several pages** come back as one table when their titles
are the same. A wide table that was split over sets of columns is joined
again. In RTF and DOCX files, tables without a title are never joined.

**Figures are skipped**, because a picture has no rows or columns. A
message says how many.

**PDF files are experimental.** A PDF holds words and positions, not
cells, so columns are worked out from the gaps between the words. Check
the result: in our own test, 39 of 618 files came back with something
wrong. A space after a bracket, as in `"5 ( 8.1)"`, is always taken for
padding. You need the pdftools package. RTF and DOCX files hold real
cells.

## See also

[`tblsave()`](https://vthanik.github.io/tblsave/reference/tblsave.md) to
write such a file.

## Examples

``` r
# ---- Example 1: Check a saved table against the data ----
#
# Save a table, read it back, and compare one column with the source.
demo <- tabular::cdisc_saf_demo[1:4, c("stat_label", "placebo", "Total")]
file <- tempfile(fileext = ".rtf")
tblsave(tabular::tabular(demo, titles = "Table 14.1.1"), file)
tables <- read_tables(file)
all.equal(tables[[1]]$placebo, demo$placebo)
#> [1] TRUE

# ---- Example 2: Titles and notes ----
#
# The details stay with the list, also when you take a part of it.
attr(tables, "details")$titles[[1]]
#> [1] "Table 14.1.1"
tables
#> 1 table
#> [[1]] Table 14.1.1: 4 x 3, confidence high
```
