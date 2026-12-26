# anything else is an error that says what works

    Code
      as_tabular(1)
    Condition
      Error in `as_tabular()`:
      ! `x` is not a table that can be saved.
      x You supplied a number.
      i Tables from gt, gtsummary, tfrmt, rtables, rlistings, flextable, huxtable, kable, kableExtra, tinytable, modelsummary, table1, formattable, xtable, htmlTable, tables and tableone are supported, and data frames.

---

    Code
      as_tabular(structure(list(), class = "tfrmt"))
    Condition
      Error in `as_tabular()`:
      ! `x` is not a table that can be saved.
      x You supplied a <tfrmt> object.
      i This is a table plan without data: use `tfrmt::print_to_gt(x, data)` first.

# an old or missing package is named

    Code
      .need("nosuchpkg", "1.0", NULL)
    Condition
      Error:
      ! Saving this table needs nosuchpkg 1.0 or newer.
      i Install it with `install.packages("nosuchpkg")`.

