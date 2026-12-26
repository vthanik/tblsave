# CLAUDE.md: tblsave

Guidance for Claude Code in this repository.

## What it is

`tblsave` saves a finished table of another R package as RTF, DOCX or PDF and
keeps its look. It exports three functions: `tblsave()`, `as_tabular()` and
`read_tables()`. The pages are written by
[tabular](https://github.com/vthanik/tabular); this package only reads the
source table and hands it over through `tabular::new_tabular()`.

## Files

- `R/tblsave.R`, `R/as_tabular.R`: the entry points.
- `R/read_gt.R`, `read_flextable.R`, `read_huxtable.R`, `read_rtables.R`,
  `read_web.R`: one reader per kind of table. gtsummary and tfrmt go through
  gt; kable, tinytable and the like go through their HTML (`html_*.R`,
  `css.R`).
- `R/losses.R`: what cannot be kept. Nothing is dropped without a warning.
- `R/read_tables.R`, `read_rtf.R`, `read_docx.R`, `read_pdf.R`: files back to
  data frames.
- `tests/testthat/test-known_styles.R`: fails when a source package gains a
  style that is not handled yet.

## After every change

```
Rscript -e "devtools::document()"
Rscript -e "devtools::test()"
Rscript -e "devtools::check(args = '--no-manual')"
air format R/ tests/
```

0 errors, 0 warnings, 0 notes before a commit.

## Rules

- A bug fix starts with a test that fails.
- The look of the source table wins over every default, also over the session
  preset of tabular.
- Text of a table or file is never evaluated. A file that is read back is
  untrusted input.
- Look up the code of a source package, never copy it: several are GPL and
  this package is MIT.
- Errors go through `cli::cli_abort()` with a class, `::` for every import, no
  tidyverse in `Imports`.
- `README.md` is generated. Edit `README.qmd` and run
  `devtools::build_readme()`.
- Every change that a user can see gets a bullet in `NEWS.md`.
- tabular is a GitHub dependency (`Remotes:`). Drop that line before a CRAN
  release, once the needed tabular is on CRAN.
