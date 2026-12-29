# tblsave 0.0.0.9000

* `read_tables()` reads the tables of an RTF, DOCX or PDF file back into data frames, whichever program made the file. Reading PDF files is experimental.

* `table_to_df()` turns a gt, gtsummary, tfrmt, rtables or rlistings table into a data frame that keeps the header, N, titles, notes and the look of each cell. It is also a script you can copy into any project, without the package (#14).

* `table_to_df()` keeps a space that stands between two tags, as in `n<sup>2</sup> <b>y</b>`, which used to print as `n^2y` (#8).

* `tblsave()` saves gt, gtsummary, tfrmt, rtables, rlistings, flextable and huxtable tables as RTF, DOCX or PDF and keeps their look.

* `tblsave()` keeps the look of gtExtras tables: bars, dots, coloured boxes and rank icons print as pictures, text that a theme hides stays hidden, and text that shows only under the mouse is named in a warning (#3).

* `tblsave()` also saves tables made with kable, kableExtra, tinytable, modelsummary, table1, formattable, xtable, htmlTable, tables and tableone, and a table in `htmltools::HTML()`.

* `tblsave()` makes a table that is wider than the page smaller, or splits its columns over pages with the first column on each, where it used to cut off the edges.

* `tblsave()` keeps the mass number and the atomic number of an isotope on one line, raised and lowered, where they used to take two lines (#12).

* `tblsave()` keeps the line under a column spanner and the small capitals of a table that the Python package great_tables wrote, and no longer warns of a scroll box that cuts nothing off (#10).

* `tblsave()` names a look-alike for Courier, Times, Helvetica and Arial, so that a computer without the font, such as most Linux servers, prints a font of the same widths and not a serif one.

* `tblsave()` keeps an indent that gt gives in percent, the lines that tidytlg draws around its title and notes, and the thin row of a gt group without a label.

* `tblsave()` works out sums in a style, such as `text-indent: calc(17px * 3)`, which the Python package great_tables writes. Such an indent or padding was dropped (#6).

* `tblsave()` writes a formula of a gt table on one line, with its letters raised and lowered, where it used to print the formula three times over. An equation of a flextable prints as its source text, not as `NA` (#5).

* `as_tabular()` turns such a table into a tabular table, to change its pages before saving.

* The website shows each kind of table next to its saved page.
